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

boundary :: Set (Int, Int) -> [[Int]]
boundary = map (map fst) . groupBy (\x y -> snd x == snd y) . sortBy (comparing snd) . outDegrees

topRow :: Set (Int, Int) -> ([Int], [Int])
topRow edges = 
    case boundary edges of
    [(corner:corners), sides, interior] -> ((corner:x), y)
        where
            topRow' :: Set (Int, Int) -> Int -> [Int] -> ([Int], [Int])
            topRow' edges v sides =
                case [v' | v' <- sides, (v, v') `Set.member` edges] of
                (v':_) -> ((v':x), y)
                    where
                        rest = delete v' sides
                        (x, y) = topRow' edges v' rest
                _ ->
                    case [v' | v' <- corners, (v, v') `Set.member` edges] of
                    (v':_) -> ([v'], concat [delete v' corners, sides, interior])
                    _ -> error "no other corner?"
            (x, y) = topRow' edges corner sides
    _ -> error "graph seems to be wrong shape"

main :: IO ()
main = do
    edges <- readEdgeList <$> getContents
    print edges
