module Main (main) where

-- main :: IO ()
-- main = putStrLn "Hello, Haskell!"

import Graphics.Gloss

newtonG :: Float
-- newtonG = 6.674e-11
newtonG = 1

bodyMass :: Float
bodyMass = 1

speedup :: Float
speedup = 100

data Body = Body {
    pos :: (Float, Float)
  , velocity :: (Float, Float)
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
        (x_comps, y_comps) = unzip $ (map $ newton b) others
        accel = (sum x_comps, sum y_comps)
      in accel : accelFold after (b:before)
      where
        others = before ++ after
        newton (thisX, thisY) (otherX, otherY) = (mag * norm_sep_x, mag * norm_sep_y)
          where
            r = dist (thisX, thisY) (otherX, otherY)
            (norm_sep_x, norm_sep_y) =
              (
                (otherX - thisX) / r
              , (otherY - thisY) / r
              )
            mag = newtonG * bodyMass ** 2 / r ** 2
        dist (thisX, thisY) (otherX, otherY) = sqrt $ (otherX - thisX) ** 2 + (otherY - thisY) ** 2
    accelFold [] _before = []

accelerations :: [Body] -> [(Float, Float)]
accelerations = accelerationsFromPoses . map pos

applyCoast :: Float -> Body -> Body
applyCoast deltaT (Body {pos = (pX, pY), velocity = (vX, vY)}) = Body {
    pos = (pX + vX * deltaT, pY + vY * deltaT)
  , velocity = (vX, vY)
}

applyAccel :: Float -> (Float, Float) -> Body -> Body
applyAccel deltaT (accelX, accelY) body = body {
  velocity =
    let
      (oldVx, oldVy) = velocity body
    in
      (oldVx + accelX * deltaT, oldVy + accelY * deltaT)
}
