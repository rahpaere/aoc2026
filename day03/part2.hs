import Control.Monad
import Data.List

readMap :: String -> [[Int]]
readMap = map (elemIndices '#') . lines

treeCoords :: [[Int]] -> [(Int, Int)]
treeCoords = concat . zipWith (\ y xs -> [(x, y) | x <- xs]) [0..]

treeSquares :: [[Int]] -> [((Int, Int), (Int, Int), (Int, Int), (Int, Int))]
treeSquares map = squares
    where
        coords = treeCoords map
        squares =
            [((x, y), (x', y'), p, q) | (x, y) <- coords, (x', y') <- coords,
                let dx = x' - x, dx >= 0,
                let dy = y' - y, dy > 0,
                (dx + dy) `mod` 2 == 0,

                let p = (x + (dx + dy) `quot` 2, y + (dy - dx) `quot` 2),
                let q = (x + (dx - dy) `quot` 2, y + (dy + dx) `quot` 2),
                p `elem` coords,
                q `elem` coords]

part1 :: String -> Int
part1 s = length . treeSquares . readMap $ s

main :: IO ()
main = part1 <$> getContents >>= print
