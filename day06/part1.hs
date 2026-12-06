import Data.Ord

import Control.Lens
import Control.Monad

import Data.List
import Data.List.Split

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty

import Data.Either

import Data.Set (Set)
import qualified Data.Set as Set

import Data.Map (Map)
import qualified Data.Map as Map

expectTwo :: [a] -> (a, a)
expectTwo [x, y] = (x, y)
expectTwo _ = error "expected two"

sortPair :: Ord a => (a, a) -> (a, a)
sortPair (x, y)
    | y < x = (y, x)
    | otherwise = (x, y)

readEdgesFrom :: String -> [(Int, Int)]
readEdgesFrom s = concat [[(src, dst), (dst, src)] | dst <- dsts]
    where
        (srcStr, dstStr) = expectTwo . splitOn "-" $ s
        src = read srcStr :: Int
        dsts = (map read . splitOn "," $ dstStr) :: [Int]

readEdgeList :: String -> Set (Int, Int)
readEdgeList = Set.fromList . concatMap readEdgesFrom . lines

vertexList :: Set (Int, Int) -> Set Int
vertexList = Set.map fst

outDegrees :: Set (Int, Int) -> [(Int, Int)]
outDegrees = map (liftM2 (,) NonEmpty.head length) . NonEmpty.group . sort . map fst . Set.toList

boundary :: Set (Int, Int) -> ([Int],[Int])
boundary = over both (map fst) . partition ((<4) . snd) . outDegrees

depthOf :: Set (Int, Int) -> Map Int Int -> Int -> Either (Int, Int) Int
depthOf edges depths v
    | null ds = Right v
    | otherwise = Left (v, minimum ds)
    where ds = [d + 1 | (v', d) <- Map.toList depths, (v, v') `Set.member` edges]

expand :: Set (Int, Int) -> (Map Int Int, [Int]) -> (Map Int Int, [Int])
expand edges (depths, vertices) = (Map.union depths . Map.fromList $ frontier', interior')
    where
        (frontier, interior) = partition isLeft . map (depthOf edges depths) $ vertices
        frontier' = map (fromLeft undefined) frontier
        interior' = map (fromRight undefined) interior

expandAll :: Set (Int, Int) -> (Map Int Int, [Int]) -> (Map Int Int, [Int])
expandAll edges x
    | x == x' = x'
    | otherwise = expandAll edges x'
    where x' = expand edges x

depths :: Set (Int, Int) -> Map Int Int
depths edges = if not . null $ unconnected then error "not connected" else ds
    where
        (peripheral, interior) = boundary edges
        m = Map.fromList [(v, 0) | v <- peripheral]
        (ds, unconnected) = expandAll edges (m, interior)

center :: Set (Int, Int) -> Int
center = fst . maximumBy (comparing snd) . Map.toList . depths

main :: IO ()
main = center . readEdgeList <$> getContents >>= print
