import Text.Parsec
import Text.Parsec.Char

import Data.Map (Map)
import qualified Data.Map as Map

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

mapLocations :: [Location] -> Map String Location
mapLocations = Map.fromList . map keyed
    where
        keyed :: Location -> (String, Location)
        keyed v@(At k _ _) = (k, v)
        keyed v@(From k _ _ _) = (k, v)
        keyed v@(Between k _ _) = (k, v)

parseLocations :: String -> Map String Location
parseLocations = either (error . show) mapLocations . parse locations ""

locate :: Map String Location -> String -> (Int, Int)
locate locs n = case locs Map.! n of
    At _ x y -> (x, y)
    Between _ a b -> ((xa + xb) `quot` 2, (ya + yb) `quot` 2)
        where
            (xa, ya) = locate locs a
            (xb, yb) = locate locs b
    From _ dx dy a -> (xa + dx, ya + dy)
        where (xa, ya) = locate locs a

main :: IO ()
main = flip locate "SHOVEL" . parseLocations <$> getContents >>= print
