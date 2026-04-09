module Main where

import qualified Graphics.Gloss                     as GG
import qualified ParticleBox.ParticleBox            as PB
import           System.IO (hSetEcho, 
                            stdin, 
                            hSetBuffering, 
                            BufferMode(NoBuffering))
main :: IO ()
main = do
    putStrLn "Press SPACE to start simulation..."
    waitForSpace
    PB.simulate 
        (GG.InWindow "Particle Simulator" (600, 600) (100, 100)) 
        GG.white 
        2000

waitForSpace :: IO ()
waitForSpace = do
    hSetBuffering stdin NoBuffering
    hSetEcho stdin False
    c <- getChar
    if c == ' '
        then return ()
        else waitForSpace