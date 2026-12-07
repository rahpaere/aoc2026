import Data.Ord
import Data.Maybe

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
            topRow' :: Int -> [Int] -> ([Int], [Int])
            topRow' v sides =
                case [v' | v' <- sides, (v, v') `Set.member` edges] of
                (v':_) -> ((v':x), y)
                    where
                        rest = delete v' sides
                        (x, y) = topRow' v' rest
                _ ->
                    case [v' | v' <- corners, (v, v') `Set.member` edges] of
                    (v':_) -> ([v'], concat [delete v' corners, sides, interior])
                    _ -> error "no other corner?"
            (x, y) = topRow' corner sides
    _ -> error "graph seems to be wrong shape"

nextRow :: Set (Int, Int) -> ([Int], [Int]) -> ([Int], [Int])
nextRow edges ([], vertices) = ([], vertices)
nextRow edges ((v:vs), vertices) =
    case [v' | v' <- vertices, (v, v') `Set.member` edges] of
    (v':_) -> ((v':x), y)
        where (x, y) = nextRow edges (vs, delete v' vertices)
    _ -> error "no node below"

rows :: Set (Int, Int) -> [[Int]]
rows edges = foldr f [] . iterate (nextRow edges) $ topRow edges
    where f x ys = if null . snd $ x then [fst x] else (fst x:ys)

coords :: [[a]] -> [(a, (Int, Int))]
coords = concat . zipWith (\i row -> [(x, (i, j)) | (x, j) <- row]) [0..] . map (flip zip [0..])

alignSmall :: [(Int, Int)] -> ((Int, Int) -> (Int, Int)) -> Maybe ((Int, Int) -> (Int, Int))
alignSmall ps@[_, _, _] xform
    | translate p2 == (10, 22) && translate p3 == (12, 20) = Just (translate . xform)
    | otherwise = Nothing
    where
        [(x1, y1), p2, p3] = map xform ps
        (dx, dy) = (11 - x1, 20 - y1)
        translate (x, y) = (x + dx, y + dy)
alignSmall _ _ = Nothing

alignLarge :: [(Int, Int)] -> ((Int, Int) -> (Int, Int)) -> Maybe ((Int, Int) -> (Int, Int))
alignLarge ps@[_, _, _] xform
    | translate p2 == (29, 59) && translate p3 == (56, 35) = Just (translate . xform)
    | otherwise = Nothing
    where
        [(x1, y1), p2, p3] = map xform ps
        (dx, dy) = (47 - x1, 30 - y1)
        translate (x, y) = (x + dx, y + dy)
alignLarge _ _ = Nothing

xforms :: [(Int, Int) -> (Int, Int)]
xforms = [
    \(x, y) -> (x, y),
    \(x, y) -> (x, 2 - y),
    \(x, y) -> (2 - x, 2 - y),
    \(x, y) -> (2 - x, y),
    \(y, x) -> (x, y),
    \(y, x) -> (x, 2 - y),
    \(y, x) -> (2 - x, 2 - y),
    \(y, x) -> (2 - x, y)]

solveSmall :: Set (Int, Int) -> (Int, Int)
solveSmall edges =
    case solns of
    [f] -> f p7
    _ -> error "unexpected number of solutions"
    where
        cs = coords . rows $ edges
        p1 = fromJust . lookup 1 $ cs
        p2 = fromJust . lookup 2 $ cs
        p3 = fromJust . lookup 3 $ cs
        p7 = fromJust . lookup 7 $ cs
        solns = mapMaybe (alignSmall [p1, p2, p3]) xforms

solveLarge :: Set (Int, Int) -> (Int, Int)
solveLarge edges =
    case solns of
    [f] -> f p2026
    _ -> error "unexpected number of solutions"
    where
        cs = coords . rows $ edges
        p1 = fromJust . lookup 1 $ cs
        p2 = fromJust . lookup 2 $ cs
        p3 = fromJust . lookup 3 $ cs
        p2026 = fromJust . lookup 2026 $ cs
        solns = mapMaybe (alignLarge [p1, p2, p3]) xforms

main :: IO ()
main = solveLarge . readEdgeList <$> getContents >>= print
