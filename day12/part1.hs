import Control.Lens
import Data.List
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe
import Data.Ord
import Data.Set (Set)
import qualified Data.Set as Set
import Parse
import Rooms

-- Floyd–Warshall all-pairs shortest paths algorithm
costs :: Mundane -> DistanceMap
costs floorPlan = Map.fromList . mapMaybe doorCost $ doorPairs
  where
    nesw :: Coords -> Set Coords
    nesw (x, y) = Set.fromList [(x, y - 1), (x, y + 1), (x - 1, y), (x + 1, y)]

    neighbors :: Coords -> Set Coords
    neighbors coords = floorPlan `Set.intersection` nesw coords

    weights :: DistanceMap
    weights =
      Map.union
        (Map.fromList [((a, a), 0) | a <- Set.toList floorPlan])
        (Map.fromList [((a, b), 1) | a <- Set.toList floorPlan, b <- Set.toList $ neighbors a])

    f :: DistanceMap -> Coords -> Coords -> Coords -> DistanceMap
    f costs k i j = case (Map.lookup (i, k) costs, Map.lookup (k, j) costs) of
      (Just x, Just y) -> Map.insertWith min (i, j) (x + y) costs
      _ -> costs

    g :: DistanceMap -> Coords -> Coords -> DistanceMap
    g costs k i = foldl' (\costs' j -> f costs' k i j) costs floorPlan

    h :: DistanceMap -> Coords -> DistanceMap
    h costs k = foldl' (\costs' i -> g costs' k i) costs floorPlan

    costs :: DistanceMap
    costs = foldl' (\costs' k -> h costs' k) weights floorPlan

    comparingYFirst :: Coords -> Coords -> Ordering
    comparingYFirst = comparing . uncurry . flip $ (,)

    doorCoords :: Coords -> Coords
    doorCoords c
      | c == west = minimum floorPlan
      | c == east = maximum floorPlan
      | c == north = minimumBy comparingYFirst floorPlan
      | c == south = maximumBy comparingYFirst floorPlan
      | otherwise = error $ show c ++ " is not a door"

    doorCost :: (Coords, Coords) -> Maybe ((Coords, Coords), Int)
    doorCost doors = case cost of
      Just n -> Just (doors, n)
      Nothing -> Nothing
      where
        cost = Map.lookup (over both doorCoords doors) costs

main :: IO ()
main = print =<< parseRooms <$> getContents
