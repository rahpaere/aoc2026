import Data.List
import Text.Parsec

data Operation = AccPlus Int | MinusAcc Int deriving (Show)

type Condition = Maybe (Ordering, Int)

type Instruction = (Operation, Condition)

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

evalOperation :: Operation -> Int -> Int
evalOperation (AccPlus x) = (+ x)
evalOperation (MinusAcc x) = (x -)

evalInstruction :: Instruction -> Int -> Int
evalInstruction (op, Nothing) x = evalOperation op x
evalInstruction (op, Just (order, y)) x =
  if x `compare` y == order then evalOperation op x else x

evalInstructions :: [Instruction] -> Int -> Int
evalInstructions instrs acc = foldl' (flip evalInstruction) acc instrs

invertOperation :: Operation -> Int -> Int
invertOperation (AccPlus x) = (subtract x)
invertOperation (MinusAcc x) = (x -)

invertInstruction :: Instruction -> Int -> [Int]
invertInstruction (op, Nothing) x = [invertOperation op x]
invertInstruction (op, Just (order, y)) x =
  (if x `compare` y /= order then [x] else [])
    ++ (if x' `compare` y == order then [x'] else [])
  where
    x' = invertOperation op x

solve :: [Instruction] -> Int -> [Int]
solve [] x = [x]
solve (instr : instrs) x = nub . concatMap (solve instrs) $ invertInstruction instr x

part2 :: String -> Int
part2 = length . (`solve` 2026) . reverse . parseInput

main :: IO ()
main = print =<< part2 <$> getContents
