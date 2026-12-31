module Main (main) where

import CircularBuffer
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (toList)
import Graphics.Gloss
import Graphics.Gloss.Data.Vector (magV, mulSV, normalizeV, rotateV)

type Trail = CircularBuffer Point

-- Num2 vector addition
infixl 6 #+#
(#+#) :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
(x1, y1) #+# (x2, y2) = (x1 + x2, y1 + y2)

-- Num2 vector subtraction
infixl 6 #-#
(#-#) :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
(x1, y1) #-# (x2, y2) = (x1 - x2, y1 - y2)

-- divide vector by scalar
divVS :: Vector -> Float -> Vector
divVS (x, y) d = (x / d, y / d)

newtonG :: Float
newtonG = 6.674e-11 -- (m^3 / kg s^2)

auInMeters :: Float
auInMeters = 1.496e11

stellarMassInKg :: Float
stellarMassInKg = 1.988e30

newtonGStars :: Float
newtonGStars = newtonG * (1e2 / auInMeters) ** 3 * stellarMassInKg

speedup :: Float
speedup = 7 * 24 * 3600

data Body = Body
  { pos :: Point
  , velocity :: Vector
  , mass :: Float
  , drawColor :: Color
  }

scaleToStellar :: Body -> Body
scaleToStellar (Body standardPos standardVelocity standardMass c) =
  Body
    { pos = mulSV (1e2 / auInMeters) standardPos
    , velocity = mulSV (1e2 / auInMeters) standardVelocity
    , mass = standardMass / stellarMassInKg
    , drawColor = c
    }

initBodies :: [Body]
initBodies =
  [ Body
      { pos = (-80, -50)
      , velocity = (7e-2, 0)
      , mass = 1
      , drawColor = blue
      }
  , Body
      { pos = (-80, 50)
      , velocity = (-7e-2, 0)
      , mass = 1
      , drawColor = blue
      }
  ]

solarSystem :: [Body]
solarSystem =
  map
    scaleToStellar
    [ Body -- a star similar to the sun
        { pos = (0.0, 0.0)
        , velocity = (0.0, 0.0)
        , mass = 1.988e30
        , drawColor = yellow
        }
    , Body -- a planet similar to mercury
        { pos = (57.909e9, 0.0)
        , velocity = (0.0, 47.36e3)
        , mass = 0.33011e24
        , drawColor = rose
        }
    , Body -- a planet similar to venus
        { pos = (108.209e9, 0.0)
        , velocity = (0.0, 35.02e3)
        , mass = 4.8675e24
        , drawColor = makeColor 0.89 0.62 0.11 1.0
        }
    , Body -- a planet similar to earth
        { pos = (149.596e9, 0.0)
        , velocity = (0.0, 29.78e3)
        , mass = 5.9724e24
        , drawColor = blue
        }
    , Body -- a planet similar to mars
        { pos = (227.923e9, 0.0)
        , velocity = (0.0, 24.07e3)
        , mass = 0.64171e24
        , drawColor = red
        }
    , Body -- a planet similar to jupiter
        { pos = (778.570e9, 0.0)
        , velocity = (0.0, 13e3)
        , mass = 1898.19e24
        , drawColor = orange
        }
    , Body -- a planet similar to saturn
        { pos = (1433.529e9, 0.0)
        , velocity = (0.0, 9.68e3)
        , mass = 568.34e24
        , drawColor = makeColor 0.7725 0.6706 0.4314 1.0
        }
    , Body -- a planet similar to uranus
        { pos = (2872.463e9, 0.0)
        , velocity = (0.0, 6.80e3)
        , mass = 86.813e24
        , drawColor = makeColor 0.6745 0.8980 0.9333 1.0
        }
    , Body -- a planet similar to neptune
        { pos = (4495.060e9, 0.0)
        , velocity = (0.0, 5.43e3)
        , mass = 102.413e24
        , drawColor = makeColor 0.486 0.718 0.733 1.0
        }
    ]

trailSize :: Int
trailSize = 400

withTrails :: [Body] -> [(Body, Trail)]
withTrails = map (\b -> (b, newCB trailSize))

main :: IO ()
main =
  simulate
    (InWindow "Static Gloss" (400, 400) (100, 100)) -- Window title, size, position
    (greyN 0.5)
    60
    (withTrails solarSystem)
    renderBodiesAndTrails
    (const (updateWithTrail . (speedup *)))

tStep :: Float
tStep = 3600

updateWithTrail :: Float -> [(Body, Trail)] -> [(Body, Trail)]
updateWithTrail dt = uncurry zip . first (update dt) . unzip . map updateTrail
 where
  updateTrail (b, tr) = (b, push (pos b) tr)

-- subdivide the time delta
update :: Float -> [Body] -> [Body]
update dt = if dt < tStep then step (max dt 0) else let dt' = dt - tStep in update dt' . step tStep

step :: Float -> [Body] -> [Body]
step dt bodies = (zipWith (applyAccel dt) (accelerations bodies) . map (applyCoast dt)) bodies

renderBody :: Body -> Picture
renderBody (Body{pos = (x, y), drawColor = c}) = translate x y $ color c (circleSolid 10)

renderBodiesAndTrails :: [(Body, Trail)] -> Picture
-- renderBodies = pictures . map renderBody
renderBodiesAndTrails bodiesAndTrails = pictures $ rectangleSolid 5000 1 : concatMap (\(b, t) -> [renderBody b, color (drawColor b) $ line $ toList t]) bodiesAndTrails

picsToRender :: [Body] -> [Picture]
picsToRender bodies = rectangleSolid 5000 1 : map renderBody bodies

accelerationsFromPoses :: [((Float, Float), Float)] -> [(Float, Float)]
accelerationsFromPoses posesAndMasses = accelFold posesAndMasses []
 where
  accelFold (b : after) before =
    let
      accelItems = (map $ newton b) others
      accel = foldl' (#+#) (0, 0) accelItems
     in
      accel : accelFold after (b : before)
   where
    others = before ++ after
    newton (thisPose, _thisM) (otherPose, otherM) = mulSV mag normSep
     where
      r = dist thisPose otherPose
      normSep = divVS (otherPose #-# thisPose) r
      mag = newtonGStars * otherM / (r ** 2 + eps ** 2)
      eps = 1e-2
    dist this other = magV $ other #-# this
  accelFold [] _before = []

accelerations :: [Body] -> [(Float, Float)]
accelerations = accelerationsFromPoses . map (\b -> (pos b, mass b))

applyCoast :: Float -> Body -> Body
applyCoast deltaT body =
  body
    { pos = pos body #+# mulSV deltaT (velocity body)
    }

applyAccel :: Float -> (Float, Float) -> Body -> Body
applyAccel deltaT accel body =
  body
    { velocity = velocity body #+# mulSV deltaT accel
    }
