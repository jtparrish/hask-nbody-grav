module Main (main) where

-- main :: IO ()
-- main = putStrLn "Hello, Haskell!"

import Graphics.Gloss
import Graphics.Gloss.Data.Vector (mulSV, magV, normalizeV, rotateV)

infixl 6 #+#
(#+#) :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
(x1, y1) #+# (x2, y2) = (x1 + x2, y1 + y2)

infixl 6 #-#
(#-#) :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
(x1, y1) #-# (x2, y2) = (x1 - x2, y1 - y2)

divSV :: Vector -> Float -> Vector
divSV (x, y) d = (x / d, y / d)

newtonG :: Float
-- newtonG = 6.674e-11
newtonG = 1

bodyMass :: Float
bodyMass = 1

speedup :: Float
speedup = 100

data Body = Body {
    pos :: Point
  , velocity :: Vector
}

initBodies :: [Body]
initBodies =
  [
    Body {
        pos = (-80, -50)
      , velocity = (7e-2, 0)
    }
  , Body {
        pos = (-80, 50)
      , velocity = (-7e-2, 0)
    }
  ]

main :: IO ()
-- main = display
--   (InWindow "Static Gloss" (400, 400) (100, 100)) -- Window title, size, position
--   white                                          -- Background color
--   picture                                        -- Picture to draw

main = simulate
  (InWindow "Static Gloss" (400, 400) (100, 100)) -- Window title, size, position
  white
  60
  initBodies
  renderBodies
  (const update)

update :: Float -> [Body] -> [Body]
update dt bodies =
  let
    dt' = speedup * dt
  in
    map (uncurry (applyAccel dt')) . zip (accelerations bodies) . (map (applyCoast dt')) $ bodies


-- picture :: Picture
-- picture = pictures
--   [ color red (circleSolid 80)
--   , translate (-60) (-120) $ scale 0.2 0.2 $ text "Hello Gloss!"
--   , renderBodies initBodies
--   ]

renderBody :: Body -> Picture
renderBody (Body {pos = (x, y)}) = translate x y $ color blue (circleSolid 20)

renderBodies :: [Body] -> Picture
renderBodies = pictures . map renderBody

accelerationsFromPoses :: [(Float, Float)] -> [(Float, Float)]
accelerationsFromPoses poses = accelFold poses []
  where
    accelFold (b:after) before =
      let
        accelItems = (map $ newton b) others
        accel = foldl' (#+#) (0, 0) accelItems
      in accel : accelFold after (b:before)
      where
        others = before ++ after
        newton this other = mulSV mag norm_sep
          where
            r = dist this other
            norm_sep = divSV (other #-# this)  r
            mag = newtonG * bodyMass ** 2 / r ** 2
        dist this other  = magV $ other #-# this
    accelFold [] _before = []

accelerations :: [Body] -> [(Float, Float)]
accelerations = accelerationsFromPoses . map pos

applyCoast :: Float -> Body -> Body
applyCoast deltaT body = body {
    pos = pos body #+# mulSV deltaT (velocity body)
}

applyAccel :: Float -> (Float, Float) -> Body -> Body
applyAccel deltaT accel body = body {
  velocity = velocity body #+# mulSV deltaT accel
}
