module ParticleBox.ParticleBox where 

import qualified Graphics.Gloss                       as GG
import qualified Graphics.Gloss.Interface.IO.Simulate as GG
import           Graphics.Gloss.Data.ViewPort
import qualified Particle                             as P
import           Linear.V2
import           Linear.Vector
import           Data.IORef
import           Data.Time
import           Data.List (foldl')
import qualified Data.Vector as V
import qualified CollisionEngine.CollisionEngine      as CE

data RenderState = RenderState
    { lastRenderTime :: !UTCTime
    , visualFPS      :: !Double
    }
data Model = Model { particles :: !(V.Vector P.Particle) }

type Force =        V2 Float
type Acceleration = V2 Float

render :: IORef RenderState -> Model -> IO GG.Picture
render ref model = do
    now <- getCurrentTime

    RenderState lastTime fpsPrev <- readIORef ref

    let dt = realToFrac (diffUTCTime now lastTime)
        fpsInstant = if dt > 0 then 1 / dt else 0

        alpha = 0.1
        fpsSmoothed = (1 - alpha) * fpsPrev + alpha * fpsInstant

    writeIORef ref (RenderState now fpsSmoothed)

    return $ GG.pictures $
        drawWalls
        : drawFPS fpsSmoothed
        : V.toList (V.map drawParticle (particles model))

drawWalls :: GG.Picture
drawWalls = GG.lineLoop $ GG.rectanglePath (toPixels aLength) (toPixels bLength)

drawParticle :: P.Particle -> GG.Picture 
drawParticle (P.Particle _ (V2 x y) _) = 
    GG.translate x' y' $ color particleShape
    where 
        x'    = toPixels x 
        y'    = toPixels y 
        color = GG.color (GG.withAlpha 0.6 GG.black)

drawFPS :: Double -> GG.Picture
drawFPS fps =
  GG.translate (-200) 260 $
    GG.scale 0.1 0.1 $
      GG.color GG.black $
        GG.text ("FPS: " ++ show (round fps))
    
update :: ViewPort -> P.TimeStep -> Model -> IO Model
update _ dt model = do 
  let ps   = particles model 
      grid = CE.buildGrid ps

  return $
    model
      { particles = V.map (updateParticle grid) (particles model) }
      
  where
    
    updateParticle grid p@(P.Particle idx pos vel) = 
        let neighbors = CE.nearby grid p
            colliders = filter (CE.collides dotSize p) neighbors 
            vel' = vel * boundaryCondition (P.Particle idx pos vel)
            vel'' = foldl' (CE.resolveCollision p) vel' colliders
            
            pos' = P.position p + vel' ^* dt 
        in P.Particle (P.index p) pos' vel''

simulate :: GG.Display -> GG.Color -> Int -> IO()
simulate display color numParticles = do 
    now <- getCurrentTime
    renderStateRef <- newIORef (RenderState now 0)
    GG.simulateIO display color 60 (initialModel numParticles) (render renderStateRef) update

particleShape :: GG.Picture 
particleShape = GG.circleSolid (toPixels dotSize)

toPixels :: Float -> Float 
toPixels = (* 100.0)

dotSize :: Float 
dotSize = 0.025

aLength :: Float
aLength = 5

bLength :: Float
bLength = 5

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
initialModel numParticles =
  Model { particles = V.generate numParticles mkParticle }
  where

    cols = ceiling (sqrt (fromIntegral numParticles))

    mkParticle i =
      let angle = fromIntegral i * (1.05 * pi / fromIntegral numParticles)
          radius = 1.0

          x = radius * cos angle
          y = radius * sin angle

          vx = cos angle
          vy = sin angle
      in P.Particle i (V2 x y) (V2 vx vy)

