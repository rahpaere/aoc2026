import Data.List

import Data.Set (Set)
import qualified Data.Set as Set

readMap :: String -> [[Int]]
readMap = map (elemIndices '#') . lines

treeCols :: [[Int]] -> [Int]
treeCols = nub . concat

treeRows :: [[Int]] -> [Int]
treeRows = map fst . filter (not . null . snd) . zip [0..]

treeCoords :: [[Int]] -> Set (Int, Int)
treeCoords = Set.fromList . concat . zipWith (\ x ys -> [(x, y) | y <- ys]) [0..]

rectExists :: Set (Int, Int) -> ((Int, Int), (Int, Int)) -> Bool
rectExists points ((x1, y1), (x2, y2)) = corners `Set.isSubsetOf` points
    where corners = Set.fromList [(x, y) | x <- [x1, x2], y <- [y1, y2]]

treeSquares :: [[Int]] -> [((Int, Int), (Int, Int))]
treeSquares map = filter (rectExists coords) candidates
    where
        cols = treeCols map
        rows = treeRows map
        coords = treeCoords map
        candidates =
            [((x1, y1), (x2, y2)) |
                x1 <- cols, x2 <- cols, x1 < x2,
                y1 <- rows, y2 <- rows, y1 < y2,
                x2 - x1 == y2 - y1]

part1 :: String -> Int
part1 s = length . treeSquares . readMap $ s

main :: IO ()
main = part1 <$> getContents >>= print
