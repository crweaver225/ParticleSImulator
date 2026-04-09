module Particle 
( Particle (..)
, Velocity
, Position 
, Index
, TimeStep
) where

import Linear.V2

type Position = V2 Float
type Velocity = V2 Float
type Index    = Int 
type TimeStep = Float 

data Particle = Particle 
    { index    :: !Index
    , position :: !Position 
    , velocity :: !Velocity
    } deriving (Show)

instance Eq Particle where 
    particleA == particleB = index particleA == index particleB