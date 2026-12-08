import Debug.Trace
import Data.List
import Data.Maybe

import Text.Parsec
import Text.Parsec.Char

type Name = String

data Location = At Name Int Int | From Name Int Int Name | Between Name Name Name deriving (Show, Eq)

name :: Parsec String () Name
name = many1 upper

ordinate :: Parsec String () Int
ordinate = read <$> ((option "" $ string "-") <* (optional $ string "+")) <> many1 digit

locAt :: Parsec String () Location
locAt = At <$> name <* string' " is at " <*> ordinate <* char ',' <*> ordinate

locFrom :: Parsec String () Location
locFrom = From <$> name <* string' " is " <*> ordinate <* char ',' <*> ordinate <* string' " from " <*> name

locBetween :: Parsec String () Location
locBetween = Between <$> name <* string' " is between " <*> name <* string' " and " <*> name

location :: Parsec String () Location
location = choice . map try $ [locAt, locFrom, locBetween]

locations :: Parsec String () [Location]
locations = location `sepEndBy` endOfLine <* eof

keyed :: Location -> (Name, Location)
keyed v@(At k _ _) = (k, v)
keyed v@(From k _ _ _) = (k, v)
keyed v@(Between k _ _) = (k, v)

parseLocations :: String -> [Location]
parseLocations = either (error . show) id . parse locations ""

{-
markTheSpot :: Name -> Map Name Location -> Map Name Location
markTheSpot spot locs
    | spot `Map.member` locs = trace (spot ++ " already in map") locs
    | otherwise = foldr includeInMap locs . traceShowId . mapMaybe (workBackwards spot) . Map.elems . trace ("adding " ++ spot ++ "...") $ locs

includeInMap :: (Name, Location) -> Map Name Location -> Map Name Location
includeInMap (n, loc) locs = markTheSpot n $ uncurry Map.insert (keyed loc) locs

workBackwards :: Name -> Location -> Maybe (Name, Location)
workBackwards spot loc@(From n dx dy n')
    | n' == spot = Just (n, From n' (-dx) (-dy) n)
    | otherwise = trace ("not " ++ show loc) Nothing
workBackwards spot loc@(Between n a b)
    | a == spot = Just (b, Between a n b)
    | b == spot = Just (a, Between b a n)
    | otherwise = trace ("not " ++ show loc) Nothing
workBackwards _ loc = trace ("not " ++ show loc) Nothing
-}

locate :: Name -> [Location] -> Maybe (Int, Int)
locate goal allLocs =
    case nub . mapMaybe f $ allLocs of
    [coords] -> Just coords
    _:_ -> error $ "conflicting results for " ++ goal
    _ -> Nothing
    where
        f :: Location -> Maybe (Int, Int)
        f (At n' x y) | n' == goal = Just (x, y)
        f (Between n' n1 n2) | n' == goal =
            case (locate n1 allLocs, locate n2 allLocs) of
            (Just (x1, y1), Just (x2, y2)) -> Just ((x1 + x2) `quot` 2, (y1 + y2) `quot` 2)
            _ -> Nothing
        f (From n' dx dy base) | n' == goal =
            case locate base allLocs of
            Just (x, y) -> Just (x + dx, y + dy)
            _ -> Nothing
        f _ = Nothing

main :: IO ()
main = locate "SHOVEL" . parseLocations <$> getContents >>= print
