module Main where

import qualified Graphics.Gloss as GG
import qualified ParticleBox.ParticleBox as PB
import Control.Concurrent (threadDelay)

main :: IO ()
main = do
    threadDelay (5 * 1000000)  -- microseconds
    PB.simulate 
        (GG.InWindow "Particle Simulator" (600, 600) (100, 100)) 
        GG.white 
        1000