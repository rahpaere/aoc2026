module Rooms
  ( Coords,
    DistanceMap,
    Name,
    Recursive,
    Mundane,
    Room (Room),
    north,
    east,
    south,
    west,
    doors,
    doorPairs,
  )
where

import Data.Map (Map)
import Data.Set (Set)

type Coords = (Int, Int)

type DistanceMap = Map (Coords, Coords) Int

type Name = Char

type Recursive = Map Coords Name

type Mundane = Set Coords

data Room = Room {_name :: Name, _recursive :: Recursive, _mundane :: Mundane} deriving (Show)

north :: Coords
north = (1, 0)

east :: Coords
east = (2, 1)

south :: Coords
south = (1, 2)

west :: Coords
west = (0, 1)

doors :: [Coords]
doors = [north, east, south, west]

doorPairs :: [(Coords, Coords)]
doorPairs = [(from, to) | from <- doors, to <- doors, from /= to]
