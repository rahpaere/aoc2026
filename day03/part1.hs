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
                let d = x' - x,
                d > 0, d == y' - y,

                let p = (x, y'),
                let q = (x', y),
                p `elem` coords,
                q `elem` coords]

part1 :: String -> Int
part1 s = length . treeSquares . readMap $ s

main :: IO ()
main = part1 <$> getContents >>= print
