module Parse (parseRooms) where

import Data.List
import qualified Data.Map as Map
import qualified Data.Set as Set
import Rooms
import Text.Parsec

header :: Parsec String () Char
header = string' "Room \"" *> anyChar <* string' "\":" <* newline

para :: Parsec String () [String]
para = endBy1 (many1 (noneOf "\n")) newline

recursive :: Parsec String () Recursive
recursive = Map.fromList . coordinates <$> para

mundane :: Parsec String () Mundane
mundane = Set.fromList . openSpaces <$> para

room :: Parsec String () Room
room = Room <$> (header <* newline) <*> (recursive <* newline) <*> mundane

rooms :: Parsec String () [Room]
rooms = sepEndBy1 room (count 2 newline) <* eof

parseRooms :: String -> [Room]
parseRooms s = either (error . show) id $ parse rooms "" s

coordinates :: [[a]] -> [((Int, Int), a)]
coordinates = concatMap (\(y, xs) -> zipWith (\x a -> ((x, y), a)) [0 ..] xs) . zip [0 ..]

openSpaces :: [String] -> [(Int, Int)]
openSpaces = concat . zipWith (\y xs -> [(x, y) | x <- xs]) [0 ..] . map (elemIndices '.')
