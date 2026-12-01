import Data.List

readNumbers :: String -> [Int]
readNumbers = map read . words

countItems :: [Int] -> (Int, Int)
countItems [] = (0, 0)
countItems items@(x:_) = (length items, x)

counts :: [Int] -> [(Int, Int)]
counts = sortBy (flip compare) . map countItems . group . sort

part1 :: String -> Int
part1 = product . map snd . take 3 . counts . readNumbers

main = interact $ show . part1
