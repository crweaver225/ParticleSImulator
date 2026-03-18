module ParticleBox.ParticleBox where 

import qualified Graphics.Gloss               as GG
import           Graphics.Gloss.Data.ViewPort
import qualified Particle                     as P
import           Linear.V2
import           Linear.Vector

type Model =       [P.Particle]
type Force =        V2 Float
type Acceleration = V2 Float

render :: Model -> GG.Picture 
render = GG.pictures . (:) drawWalls . fmap drawParticle 

drawWalls :: GG.Picture
drawWalls = GG.lineLoop $ GG.rectanglePath (toPixels aLength) (toPixels bLength)

drawParticle :: P.Particle -> GG.Picture 
drawParticle (P.Particle _ (V2 x y) _) = 
    GG.translate x' y' $ color (GG.circleSolid $ toPixels dotSize)
    where 
        x'    = toPixels x 
        y'    = toPixels y 
        color = GG.color (GG.withAlpha 0.6 GG.blue)
    
update :: ViewPort -> P.TimeStep -> Model -> Model
update _ dt particles = map updateParticle particles
  where
    updateParticle particle@(P.Particle idx pos vel) = 
        let pos' = pos + vel' ^* dt
            vel' = vel * (boundaryCondition particle)
        in P.Particle idx pos' vel'

simulate :: GG.Display -> GG.Color -> Int -> IO()
simulate display color numParticles = do 
    GG.simulate display color 60 (initialModel numParticles) render update

toPixels :: Float -> Float 
toPixels = (* 100.0)

dotSize :: Float 
dotSize = 0.025

aLength :: Float
aLength = 7.0

bLength :: Float
bLength = 7.0

boundaryCondition :: P.Particle -> V2 Float 
boundaryCondition (P.Particle _ (V2 x y) _)
    | (x' > aLength / 2) && (y' > bLength / 2) = V2 (-1) (-1)
    | x' > aLength / 2                         = V2 (-1) 1
    | y' > bLength / 2                         = V2 1 (-1)
    | otherwise                                = V2 1 1
    where 
        x' = (abs x) + dotSize
        y' = (abs y) + dotSize

initialModel :: Int -> Model 
initialModel numParticles = [ P.Particle 1 (V2 0 0) (V2 vx vy) | i <- [0 .. numParticles - 1],
                                                                   let vx = cos particleAngle
                                                                       vy = sin particleAngle
                                                                       particleAngle = fromIntegral i * 0.01]