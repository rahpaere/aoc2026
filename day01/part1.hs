import Control.Monad

import Data.List

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty

readNumbers :: String -> [Int]
readNumbers = map read . words

countItems :: NonEmpty Int -> (Int, Int)
countItems = liftM2 (,) length NonEmpty.head

counts :: [Int] -> [(Int, Int)]
counts = sortBy (flip compare) . fmap countItems . NonEmpty.group . sort

part1 :: String -> Int
part1 = product . map snd . take 3 . counts . readNumbers

main :: IO ()
main = part1 <$> getContents >>= print
