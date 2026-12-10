import Debug.Trace
import Data.List
import Data.Maybe

import Text.Parsec
import Text.Parsec.Char

import Data.Map (Map, (!))
import qualified Data.Map as Map

import Data.Set (Set)
import qualified Data.Set as Set

type Name = String
type InstrMap = Map Name [Instr]
type Coords = (Float, Float)
type LocMap = Map Name Coords

data Instr = At Name Coords | From Name Coords Name | Between Name Name Name deriving (Show, Eq)

betweenCoords :: Coords -> Coords -> Coords
betweenCoords (x1, y1) (x2, y2) = ((x1 + x2) / 2, (y1 + y2) / 2)

extendBetween :: Coords -> Coords -> Coords
extendBetween (xmid, ymid) (x, y) = (xmid * 2 - x, ymid * 2 - y)

addCoords :: Coords -> Coords -> Coords
addCoords (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

subCoords :: Coords -> Coords -> Coords
subCoords (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

nameLabel :: Parsec String () Name
nameLabel = many1 upper

ordinate :: Parsec String () Float
ordinate = read <$> ((option "" $ string "-") <* (optional $ string "+")) <> many1 digit

coordinates :: Parsec String () Coords
coordinates = (,) <$> ordinate <* char ',' <*> ordinate

atInstr :: Parsec String () Instr
atInstr = At <$> nameLabel <* string' " is at " <*> coordinates

fromInstr :: Parsec String () Instr
fromInstr = From <$> nameLabel <* string' " is " <*> coordinates <* string' " from " <*> nameLabel

betweenInstr :: Parsec String () Instr
betweenInstr = Between <$> nameLabel <* string' " is between " <*> nameLabel <* string' " and " <*> nameLabel

instruction :: Parsec String () Instr
instruction = choice . map try $ [atInstr, fromInstr, betweenInstr]

instructions :: Parsec String () [Instr]
instructions = instruction `sepEndBy` endOfLine <* eof

instrMap :: [Instr] -> InstrMap
instrMap = Map.fromListWith (++) . concatMap keyed
    where
        keyed :: Instr -> [(Name, [Instr])]
        keyed v@(At n _) = [(n, [v])]
        keyed v@(From n1 _ n2) = [(n1, [v]), (n2, [v])]
        keyed v@(Between n1 n2 n3) = [(n1, [v]), (n2, [v]), (n3, [v])]

parseLocations :: String -> InstrMap
parseLocations = either (error . show) instrMap . parse instructions ""

search :: InstrMap -> LocMap -> Set Name -> Name -> Maybe Coords
search _ known _ goal | goal `Map.member` known = Map.lookup goal known
search instrs known wanted goal =
    if (known', wanted') /= (known, wanted)
    then search instrs known' wanted' goal
    else traceShow (length known) $ traceShow (length wanted) $ Nothing
    where
        locate' :: Name -> Instr -> Maybe Coords
        locate' name (At n coords) | name == n = Just coords
        locate' name (Between n1 n2 n3)
            | name == n1 && n2 `Map.member` known && n3 `Map.member` known =
                Just (betweenCoords (known ! n2) (known ! n3))
            | name == n2 && n1 `Map.member` known && n3 `Map.member` known =
                Just (extendBetween (known ! n1) (known ! n3))
            | name == n3 && n1 `Map.member` known && n2 `Map.member` known =
                Just (extendBetween (known ! n1) (known ! n2))
        locate' name (From n1 delta n2)
            | name == n1 && n2 `Map.member` known = Just (addCoords (known ! n2) delta)
            | name == n2 && n1 `Map.member` known = Just (subCoords (known ! n1) delta)
        locate' _ _ = Nothing

        locate :: Name -> Maybe Coords
        locate name =
            case nub . mapMaybe (locate' name) $ Map.findWithDefault [] name instrs of
            [coords] -> Just coords
            [] -> Nothing
            res -> error $ "conflicting results for " ++ name ++ ": " ++ show res ++ show known

        wanting' :: Name -> Instr -> [Name]
        wanting' name (Between n1 n2 n3)
            | name == n1 = [n2, n3]
            | name == n2 = [n1, n3]
            | name == n3 = [n1, n2]
        wanting' name (From n1 delta n2)
            | name == n1 = [n2]
            | name == n2 = [n1]
        wanting' _ _ = []

        wanting :: Name -> Set Name
        wanting name = Set.fromList . concatMap (wanting' name) $ Map.findWithDefault [] name instrs

        searchName :: Name -> (LocMap, Set Name) -> (LocMap, Set Name)
        searchName name (k, w) =
            case locate name of
            Just coords -> (Map.insert name coords k, w)
            Nothing -> (k, Set.union w $ wanting name)

        (known', wanted'') = Set.foldr searchName (known, wanted) wanted
        wanted' = Set.difference wanted'' . Set.fromList . Map.keys $ known'

searchGoal :: Name -> InstrMap -> Maybe Coords
searchGoal name instrs = search instrs Map.empty (Set.singleton name) name

main :: IO ()
main = searchGoal "X" . parseLocations <$> getContents >>= print
