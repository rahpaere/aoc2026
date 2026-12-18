import Control.Lens
import Data.List.Ordered
import Text.Parsec

data Operation = AccPlus Int | MinusAcc Int deriving (Show)

type Condition = Maybe (Ordering, Int)

type Instruction = (Operation, Condition)

type Range = (Int, Int)

operand :: Parsec String () Int
operand = read <$> ((option "" $ string "-") <> many1 digit)

accEquals :: Parsec String () String
accEquals = string' "acc = "

accPlus :: Parsec String () Operation
accPlus = AccPlus <$> (string' "acc + " *> operand)

minusAcc :: Parsec String () Operation
minusAcc = MinusAcc <$> (operand <* string' " - acc")

parseOperation :: Parsec String () Operation
parseOperation = accEquals *> (accPlus <|> minusAcc)

parseGreater :: Parsec String () (Ordering, Int)
parseGreater = (,) GT <$> (string' " if acc > " *> operand)

parseLess :: Parsec String () (Ordering, Int)
parseLess = (,) LT <$> (string' " if acc < " *> operand)

parseCondition :: Parsec String () Condition
parseCondition = optionMaybe $ parseGreater <|> parseLess

parseInstruction :: Parsec String () Instruction
parseInstruction = (,) <$> parseOperation <*> parseCondition

parseInstructions :: Parsec String () [Instruction]
parseInstructions = parseInstruction `sepEndBy1` newline <* eof

parseInput :: String -> [Instruction]
parseInput = either (error . show) id . parse parseInstructions ""

invertOperation :: Operation -> Range -> Range
invertOperation (AccPlus x) (yMin, yMax) = (yMin - x, yMax - x)
invertOperation (MinusAcc x) (yMin, yMax) = (x - yMax, x - yMin)

splitRange :: Condition -> Range -> ([Range], [Range])
splitRange Nothing x = ([x], [])
splitRange (Just (ordering, y)) x@(xMin, xMax) =
  case over both ((== ordering) . (`compare` y)) x of
    (True, True) -> ([x], [])
    (True, False) -> ([(xMin, y - 1)], [(y, xMax)])
    (False, True) -> ([(y + 1, xMax)], [(xMin, y)])
    (False, False) -> ([], [x])

invertInstruction :: Instruction -> Range -> [Range]
invertInstruction (oper, cond) x = noop ++ inverted
  where
    noop = snd . splitRange cond $ x
    inverted = fst . splitRange cond . invertOperation oper $ x

mergeRanges :: [Range] -> [Range]
mergeRanges [] = []
mergeRanges [x] = [x]
mergeRanges (x@(xMin, xMax) : ys@((yMin, yMax) : rest))
  | yMin <= xMax + 1 = mergeRanges $ (xMin, max xMax yMax) : rest
  | otherwise = x : mergeRanges ys

solveInstruction :: Instruction -> [Range] -> [Range]
solveInstruction instr = mergeRanges . nubSort . concatMap (invertInstruction instr)

solve :: Int -> [Instruction] -> [Range]
solve x = foldr solveInstruction [(x, x)]

rangeSize :: Range -> Int
rangeSize (x, y) = y + 1 - x

rangesSize :: [Range] -> Int
rangesSize = sum . map rangeSize

part2 :: String -> Int
part2 = rangesSize . solve 2026 . parseInput

main :: IO ()
main = print =<< part2 <$> getContents
