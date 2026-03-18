module Main where

import qualified Graphics.Gloss as GG
import qualified ParticleBox.ParticleBox as PB

main :: IO ()
main = 
    PB.simulate 
        (GG.InWindow "Particle Simulator" (800, 800) (100, 100)) 
        GG.white 
        100