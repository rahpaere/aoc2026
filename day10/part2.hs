import Data.List
import Data.List.Split
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as Set

type Point = (Int, Int)

type State = [Point]

type Points = Set Point

data Cave = Cave
  { paths :: Points,
    robots :: State,
    shelters :: State
  }
  deriving (Show)

data Search = Search
  { parents :: Map State State,
    queue :: [State]
  }

findCoords :: (String -> [Int]) -> String -> [Point]
findCoords f =
  concatMap (\(y, xs) -> [(x, y) | x <- xs])
    . zip [0 ..]
    . map f
    . lines

readPaths :: String -> Points
readPaths = Set.fromList . (findCoords $ findIndices (not . (== '#')))

readRobots :: String -> State
readRobots = findCoords $ elemIndices '@'

readShelters :: String -> State
readShelters = findCoords $ elemIndices 'S'

readCave :: String -> Cave
readCave = Cave <$> readPaths <*> readRobots <*> readShelters

readCaves :: String -> [Cave]
readCaves = map readCave . splitOn "\n\n"

distance :: Point -> Point -> Int
distance (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

heuristic :: Cave -> State -> Int
heuristic (Cave {shelters = goal}) state = maximum $ distance <$> goal <*> state

pathTo :: (Eq a, Ord a) => Map a a -> a -> Maybe [a]
pathTo parents x = case Map.lookup x parents of
  Nothing -> Nothing
  Just y -> if x == y then Just [y] else (x :) <$> pathTo parents y

pathCost :: (Eq a, Ord a) => Map a a -> a -> Int
pathCost parents x = case pathTo parents x of
  Nothing -> maxBound
  Just path -> length path - 1

neighborPoints :: Points -> Point -> [Point]
neighborPoints floor p@(x, y) = map attempt candidates
  where
    candidates = [(x, y - 1), (x, y + 1), (x - 1, y), (x + 1, y)]

    attempt :: Point -> Point
    attempt p' = if p' `Set.member` floor then p' else p

neighborStates :: Points -> State -> [State]
neighborStates floor = transpose . map (neighborPoints floor)

solveCave :: Cave -> Int
solveCave (Cave {paths = floor, robots = start, shelters = goals}) =
  search' (Map.fromList [(start, start)]) (Set.singleton start) [start]
  where
    search' :: Map State State -> Set State -> [State] -> Int
    search' parents _ [] = pathCost parents goals
    search' parents explored (state : queue) = search' parents' explored' queue'
      where
        neighbors = Set.fromList $ neighborStates floor state
        nextStates = Set.difference neighbors explored
        explored' = Set.union explored nextStates
        queue' = queue ++ Set.toList nextStates
        parents' = Map.union parents $ Map.fromList [(n, state) | n <- Set.toList nextStates]

solveCaves :: [Cave] -> Int
solveCaves = product . map solveCave

main :: IO ()
main = print =<< solveCaves . readCaves <$> getContents
