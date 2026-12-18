import Algorithm.Search
import Data.List
import Data.List.Split
import Data.Map (Map)
import qualified Data.Map as Map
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

pathTo :: (Eq a, Ord a) => Map a a -> a -> Maybe [a]
pathTo parents x = case Map.lookup x parents of
  Nothing -> Nothing
  Just y -> if x == y then Just [y] else (x :) <$> pathTo parents y

pathCost :: (Eq a, Ord a) => Map a a -> a -> Int
pathCost parents x = case pathTo parents x of
  Nothing -> maxBound
  Just path -> length path - 1

heuristicFn :: Cave -> State -> Int
heuristicFn Cave {paths = spaces, shelters = goals} =
  maximum . map costFn
  where
    costFn :: Point -> Int
    costFn p = Map.findWithDefault maxBound p costs

    costs :: Map Point Int
    costs = search (Map.fromList [(p, p) | p <- goals]) (Set.fromList goals) goals

    search :: Map Point Point -> Set Point -> [Point] -> Map Point Int
    search parents _ [] = Map.fromList [(p, pathCost parents p) | p <- Set.toList spaces]
    search parents explored (p@(x, y) : queue) = search parents' explored' queue'
      where
        neighbors = Set.fromList [(x, y - 1), (x, y + 1), (x - 1, y), (x + 1, y)]
        nextStates = Set.difference (Set.intersection neighbors spaces) explored
        explored' = Set.union explored nextStates
        queue' = queue ++ Set.toList nextStates
        parents' = Map.union parents $ Map.fromList [(n, p) | n <- Set.toList nextStates]

neighborPoints :: Points -> Point -> [Point]
neighborPoints spaces p@(x, y) = map attempt candidates
  where
    candidates = [(x, y - 1), (x, y + 1), (x - 1, y), (x + 1, y)]

    attempt :: Point -> Point
    attempt p' = if p' `Set.member` spaces then p' else p

neighborStates :: Points -> State -> [State]
neighborStates spaces = nub . transpose . map (neighborPoints spaces)

solveCave :: Cave -> Int
solveCave cave@(Cave {paths = spaces, robots = start, shelters = goal}) =
  case aStar (neighborStates spaces) (const $ const 1) (heuristicFn cave) (== goal) start of
    Nothing -> error "no path found"
    Just (cost, _) -> cost

solveCaves :: [Cave] -> Int
solveCaves = product . map solveCave

main :: IO ()
main = print =<< solveCaves . readCaves <$> getContents
