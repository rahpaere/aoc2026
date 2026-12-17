import Control.Monad
import Control.Monad.State.Lazy
import Data.Bits
import Data.Map (Map)
import qualified Data.Map as Map
import DisjointSets (DisjointSets)
import qualified DisjointSets

type Point = (Int, Int)

type Board = Map Point Pos

data Pos = Pos {connected :: Int, obstructed :: Int} deriving (Show, Eq)

type Components = DisjointSets Point

upward = bit 0

rightward = bit 1

downward = bit 2

leftward = bit 3

everywhere = upward .|. rightward .|. downward .|. leftward

nowhere = zeroBits

unknown = Pos {connected = nowhere, obstructed = nowhere}

obstruction = Pos {connected = nowhere, obstructed = everywhere}

validPos :: Pos -> Bool
validPos Pos {connected = con, obstructed = obs} =
  con >= 0 && con < 16 && obs >= 0 && obs < 16 && con .&. obs == 0

reverseDirection :: Int -> Int
reverseDirection n = ((n .<<. 2) .|. (n .>>. 2)) .&. everywhere

readPos :: Char -> Pos
readPos '.' = unknown
readPos '#' = obstruction
readPos '-' = Pos {connected = leftward .|. rightward, obstructed = upward .|. downward}
readPos '|' = Pos {connected = upward .|. downward, obstructed = leftward .|. rightward}
readPos 'F' = Pos {connected = downward .|. rightward, obstructed = leftward .|. upward}
readPos '7' = Pos {connected = downward .|. leftward, obstructed = rightward .|. upward}
readPos 'L' = Pos {connected = upward .|. rightward, obstructed = leftward .|. downward}
readPos 'J' = Pos {connected = upward .|. leftward, obstructed = rightward .|. downward}

coordinates :: [[a]] -> [(Point, a)]
coordinates =
  concat . zipWith (\y xs -> [((x, y), item) | (x, item) <- xs]) [0 ..] . map (zip [0 ..])

readBoard :: String -> Board
readBoard =
  Map.fromList . filter ((/= obstruction) . snd) . coordinates . map (map readPos) . lines

propagate :: Board -> Board
propagate board = Map.mapWithKey (f) board
  where
    complete :: Pos -> Pos
    complete orig@(Pos {connected = con, obstructed = obs})
      | popCount con == 2 = Pos {connected = con, obstructed = complement con .&. everywhere}
      | popCount obs == 2 = Pos {connected = complement obs .&. everywhere, obstructed = obs}
      | otherwise = orig

    f :: Point -> Pos -> Pos
    f (x, y) (Pos {connected = con, obstructed = obs}) =
      complete Pos {connected = con', obstructed = obs'}
      where
        Pos {connected = upCon, obstructed = upObs} =
          Map.findWithDefault obstruction (x, y - 1) board
        Pos {connected = downCon, obstructed = downObs} =
          Map.findWithDefault obstruction (x, y + 1) board
        Pos {connected = leftCon, obstructed = leftObs} =
          Map.findWithDefault obstruction (x - 1, y) board
        Pos {connected = rightCon, obstructed = rightObs} =
          Map.findWithDefault obstruction (x + 1, y) board

        con' =
          con
            .|. (reverseDirection upCon .&. upward)
            .|. (reverseDirection downCon .&. downward)
            .|. (reverseDirection leftCon .&. leftward)
            .|. (reverseDirection rightCon .&. rightward)
        obs' =
          obs
            .|. (reverseDirection upObs .&. upward)
            .|. (reverseDirection downObs .&. downward)
            .|. (reverseDirection leftObs .&. leftward)
            .|. (reverseDirection rightObs .&. rightward)

untilFixed :: (Eq a) => (a -> a) -> a -> a
untilFixed f x
  | x == x' = x'
  | otherwise = untilFixed f x'
  where
    x' = f x

deduce :: Board -> Board
deduce = untilFixed propagate

finish :: Board -> Board
finish = untilFixed (pruneCycles . deduce)

printingTime :: Board -> Int
printingTime = sum . map printingTime' . Map.toList
  where
    printingTime' :: (Point, Pos) -> Int
    printingTime' ((x, y), p)
      | p == readPos '|' = 2 * positionFactor
      | p == readPos '-' = 3 * positionFactor
      | p == readPos 'F' = 5 * positionFactor
      | p == readPos '7' = 7 * positionFactor
      | p == readPos 'L' = 11 * positionFactor
      | p == readPos 'J' = 13 * positionFactor
      | otherwise = 0
      where
        positionFactor = 1 + y + 1000 * x

dims :: Board -> (Int, Int)
dims = maximum . Map.keys

visualize :: Board -> String
visualize board =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"-1 -1 "
    ++ (show $ maxX * 2 + 1)
    ++ " "
    ++ (show $ maxY * 2 + 1)
    ++ "\" width=\"10in\" height=\"10in\">"
    ++ traces board
    ++ "</svg>"
  where
    (maxX, maxY) = dims board

    traces :: Board -> String
    traces board = concat . map lines . Map.toList $ board

    lines :: (Point, Pos) -> String
    lines elem = concat . map (line elem) $ [upward, downward, leftward, rightward]

    line :: (Point, Pos) -> Int -> String
    line ((x, y), Pos {connected = con, obstructed = obs}) mask =
      "<line x1=\""
        ++ (show x1)
        ++ "\" y1=\""
        ++ (show y1)
        ++ "\" x2=\""
        ++ (show x2)
        ++ "\" y2=\""
        ++ (show y2)
        ++ "\" stroke=\""
        ++ color
        ++ "\" stroke-width=\""
        ++ (show width)
        ++ "\" />"
      where
        (x1, y1) = (x * 2, y * 2)
        (x2, y2)
          | mask == upward = (x * 2, y * 2 - 1)
          | mask == downward = (x * 2, y * 2 + 1)
          | mask == leftward = (x * 2 - 1, y * 2)
          | mask == rightward = (x * 2 + 1, y * 2)
          | otherwise = error "bad mask"
        (color, width) =
          case (con .&. mask /= 0, obs .&. mask /= 0) of
            (False, False) -> ("gray", 0.1)
            (True, False) -> ("black", 0.2)
            (False, True) -> ("none", 0.0)
            otherwise -> error "can't be obstructed and connected"

components :: Board -> Components
components b = execState (Map.traverseWithKey f b) DisjointSets.empty
  where
    f :: Point -> Pos -> State Components ()
    f (x, y) (Pos {connected = con}) = do
      when (con .&. upward /= 0) $ DisjointSets.union (x, y) (x, y - 1)
      when (con .&. downward /= 0) $ DisjointSets.union (x, y) (x, y + 1)
      when (con .&. leftward /= 0) $ DisjointSets.union (x, y) (x - 1, y)
      when (con .&. rightward /= 0) $ DisjointSets.union (x, y) (x + 1, y)

pruneCycles' :: Point -> Pos -> State Components Pos
pruneCycles' (x, y) (Pos {connected = con, obstructed = obs}) = do
  upLoop <-
    ((con .|. obs) .&. upward == 0 &&) <$> DisjointSets.same (x, y) (x, y - 1)
  downLoop <-
    ((con .|. obs) .&. downward == 0 &&) <$> DisjointSets.same (x, y) (x, y + 1)
  leftLoop <-
    ((con .|. obs) .&. leftward == 0 &&) <$> DisjointSets.same (x, y) (x - 1, y)
  rightLoop <-
    ((con .|. obs) .&. rightward == 0 &&) <$> DisjointSets.same (x, y) (x + 1, y)
  let mask =
        (if upLoop then upward else 0)
          .|. (if downLoop then downward else 0)
          .|. (if leftLoop then leftward else 0)
          .|. (if rightLoop then rightward else 0)
  return Pos {connected = con, obstructed = obs .|. mask}

pruneCycles :: Board -> Board
pruneCycles board =
  evalState (Map.traverseWithKey pruneCycles' board) $ components board

main :: IO ()
main = do
  b <- finish . readBoard <$> getContents
  print $ printingTime b
  putStrLn $ (show . DisjointSets.count $ components b) ++ " component(s)"
