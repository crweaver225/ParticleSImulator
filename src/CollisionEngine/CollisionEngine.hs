module CollisionEngine.CollisionEngine
    ( buildGrid
    , nearby
    , neighborCells
    , resolveCollision
    , collides
    ) where

import qualified Particle            as P 
import qualified Data.Vector.Mutable as MV
import qualified Data.Vector         as V
import           Control.Monad.ST
import           Linear.V2 
import           Linear.Metric
import           Linear.Vector

type Cell = (Int, Int)
type Grid = V.Vector [P.Particle]

cellSize :: Float 
cellSize = 0.1 

gridWidth :: Int 
gridWidth = 100

gridHeight :: Int 
gridHeight = 100 

cellOf :: P.Position -> Cell 
cellOf (V2 x y) = 
    (floor (x / cellSize)
    , floor (y / cellSize)
    )

cellIndex :: Cell -> Int 
cellIndex (cx, cy) = 
    let x = cx `mod` gridWidth
        y = cy `mod` gridHeight 
    in y * gridWidth + x 

buildGrid :: V.Vector P.Particle -> Grid
buildGrid ps = runST $ do 
    buckets <- MV.replicate (gridWidth * gridHeight) []

    V.forM_ ps $ \p -> do 
        let idx = cellIndex (cellOf (P.position p))
        lst <- MV.read buckets idx 
        MV.write buckets idx (p:lst)
    V.freeze buckets

neighborCells :: Cell -> [Cell]
neighborCells (cx, cy) = 
    [(cx+dx, cy+dy)
    | dx <- [-1,1]
    , dy <- [-1,1]
    ]

nearby :: Grid -> P.Particle -> [P.Particle]
nearby grid p = 
    let cells = neighborCells (cellOf (P.position p))
    in concatMap (\c -> grid V.! cellIndex c) cells

collides :: Float -> P.Particle -> P.Particle -> Bool 
collides dotSize (P.Particle _ (V2 x1 y1) _) (P.Particle _ (V2 x2 y2) _) =
    let dx = x1 - x2
        dy = y1 - y2 
        r = 2 * dotSize 
    in dx*dx + dy*dy < r*r

resolveCollision :: P.Particle -> P.Velocity -> P.Particle -> P.Velocity
resolveCollision p vel other =
  let pos1 = P.position p
      pos2 = P.position other
      vel2 = P.velocity other

      delta = pos1 - pos2
      dist2 = quadrance delta
  in if dist2 == 0
     then vel
     else
       let normal  = delta / pure (sqrt dist2)
           relVel  = vel - vel2
           impulse = dot relVel normal
       in vel - impulse *^ normal

