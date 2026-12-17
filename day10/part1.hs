import Data.List
import Data.List.Split
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as Set

type Point = (Int, Int)

type Points = Set Point

data Cave = Cave
  { paths :: Points,
    robots :: Points,
    shelters :: Points
  }
  deriving (Show)

data Search = Search
  { parents :: Map Point Point,
    queue :: [Point]
  }

findCoords :: (String -> [Int]) -> String -> Points
findCoords f =
  Set.fromList
    . concatMap (\(y, xs) -> [(x, y) | x <- xs])
    . zip [0 ..]
    . map f
    . lines

readPaths :: String -> Points
readPaths = findCoords $ findIndices (not . (== '#'))

readRobots :: String -> Points
readRobots = findCoords $ elemIndices '@'

readShelters :: String -> Points
readShelters = findCoords $ elemIndices 'S'

readCave :: String -> Cave
readCave = Cave <$> readPaths <*> readRobots <*> readShelters

readCaves :: String -> [Cave]
readCaves = map readCave . splitOn "\n\n"

distance :: Point -> Point -> Int
distance (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

heuristic :: Cave -> Point -> Int
heuristic (Cave {shelters = s}) p@(x, _) =
  minimum . map (distance p) . filter ((> x) . fst) . Set.toList $ s

pathTo :: Map Point Point -> Point -> Maybe [Point]
pathTo parents p =
  case Map.lookup p parents of
    Nothing -> Nothing
    Just q -> if q == p then Just [] else (p :) <$> pathTo parents q

pathCost :: Map Point Point -> Point -> Int
pathCost parents p = case pathTo parents p of
  Nothing -> maxBound
  Just path -> length path

search :: Cave -> Point -> Int
search (Cave {paths = floor, shelters = goals}) p =
  search' (Map.fromList [(p, p)]) (Set.singleton p) [p]
  where
    search' :: Map Point Point -> Set Point -> [Point] -> Int
    search' parents _ [] = minimum . map (pathCost parents) . Set.toList $ goals
    search' parents explored (p@(x, y) : queue) = search' parents' explored' queue'
      where
        neighbors = Set.fromList [(x, y - 1), (x, y + 1), (x - 1, y), (x + 1, y)]
        nextStates = Set.difference (Set.intersection neighbors floor) explored
        explored' = Set.union explored nextStates
        queue' = queue ++ Set.toList nextStates
        parents' = Map.union parents $ Map.fromList [(n, p) | n <- Set.toList nextStates]

solveCave :: Cave -> Int
solveCave cave@(Cave {robots = r}) = sum . map (search cave) . Set.toList $ r

solveCaves :: [Cave] -> Int
solveCaves = product . map solveCave

main :: IO ()
main = print =<< solveCaves . readCaves <$> getContents
