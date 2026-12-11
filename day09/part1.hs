import Data.Bits
import Data.Map (Map)
import qualified Data.Map as Map

type Board = Map (Int, Int) Pos
data Pos = Pos {connected :: Int, obstructed :: Int} deriving (Show, Eq)

upward = 0x1
rightward = 0x2
downward = 0x4
leftward = 0x8
unknown = Pos {connected = 0, obstructed = 0}
obstruction = Pos {connected = 0, obstructed = 0xf}

validPos :: Pos -> Bool
validPos Pos {connected = con, obstructed = obs} = con >= 0 && con < 16 && obs >= 0 && obs < 16 && con .&. obs == 0

reverseDirection :: Int -> Int
reverseDirection n = ((n .<<. 2) .|. (n .>>. 2)) .&. 0xf

readPos :: Char -> Pos
readPos '.' = unknown
readPos '#' = obstruction
readPos '-' = Pos {connected = leftward .|. rightward, obstructed = upward .|. downward}
readPos '|' = Pos {connected = upward .|. downward, obstructed = leftward .|. rightward}
readPos 'F' = Pos {connected = downward .|. rightward, obstructed = leftward .|. upward}
readPos '7' = Pos {connected = downward .|. leftward, obstructed = rightward .|. upward}
readPos 'L' = Pos {connected = upward .|. rightward, obstructed = leftward .|. downward}
readPos 'J' = Pos {connected = upward .|. leftward, obstructed = rightward .|. downward}

coordinates :: [[a]] -> [((Int, Int), a)]
coordinates = concat . zipWith (\ y xs -> [((x, y), item) | (x, item) <- xs]) [0..] . map (zip [0..])

readBoard :: String -> Board
readBoard = Map.fromList . coordinates . map (map readPos) . lines

propagate :: Board -> Board
propagate board = Map.mapWithKey (f) board
    where
        complete :: Pos -> Pos
        complete orig@(Pos {connected = con, obstructed = obs})
            | popCount con == 2 = Pos {connected = con, obstructed = complement con .&. 0xf}
            | popCount obs == 2 = Pos {connected = complement obs .&. 0xf, obstructed = obs}
            | otherwise = orig

        f (x, y) (Pos {connected = con, obstructed = obs}) = complete Pos {connected = con', obstructed = obs'}
            where
                Pos {connected = upCon, obstructed = upObs} =
                    Map.findWithDefault obstruction (x, y - 1) board
                Pos {connected = downCon, obstructed = downObs} =
                    Map.findWithDefault obstruction (x, y + 1) board
                Pos {connected = leftCon, obstructed = leftObs} =
                    Map.findWithDefault obstruction (x - 1, y) board
                Pos {connected = rightCon, obstructed = rightObs} =
                    Map.findWithDefault obstruction (x + 1, y) board

                con' = con .|. (reverseDirection upCon .&. upward) .|. (reverseDirection downCon .&. downward) .|. (reverseDirection leftCon .&. leftward) .|. (reverseDirection rightCon .&. rightward)
                obs' = obs .|. (reverseDirection upObs .&. upward) .|. (reverseDirection downObs .&. downward) .|. (reverseDirection leftObs .&. leftward) .|. (reverseDirection rightObs .&. rightward)

untilFixed :: Eq a => (a -> a) -> a -> a
untilFixed f x
    | x == x' = x'
    | otherwise = untilFixed f x'
    where x' = f x

deduce :: Board -> Board
deduce = untilFixed propagate

printTime :: Board -> Int
printTime = sum . map printTime' . Map.toList
    where
        printTime' :: ((Int, Int), Pos) -> Int
        printTime' ((x, y), p)
            | p == readPos '|' = 2 * positionFactor
            | p == readPos '-' = 3 * positionFactor
            | p == readPos 'F' = 5 * positionFactor
            | p == readPos '7' = 7 * positionFactor
            | p == readPos 'L' = 11 * positionFactor
            | p == readPos 'J' = 13 * positionFactor
            | otherwise = 0
            where positionFactor = 1 + y + 1000 * x

main :: IO ()
main = printTime . deduce . readBoard <$> getContents >>= print
