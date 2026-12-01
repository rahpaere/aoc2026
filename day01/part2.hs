import Data.List

readNumbers :: String -> [Int]
readNumbers = map read . words

countItems :: [Int] -> (Int, Int)
countItems items
    | null items = (0, undefined)
    | (x:_) <- items = (length items, x)

counts :: [Int] -> [(Int, Int)]
counts = sort . map countItems . group . sort

part2 :: String -> Int
part2 = product . map snd . take 3 . counts . readNumbers

main = interact $ show . part2
