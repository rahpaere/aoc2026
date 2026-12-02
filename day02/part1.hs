import Data.List
import Data.Maybe

colors = "roygbv"

colorNum :: Char -> Int
colorNum = fromJust . (`elemIndex` colors)

distance :: Int -> Int -> Int
distance x y = m - ((x - y) `mod` m)
    where m = length colors

totalDistance :: [Int] -> Int
totalDistance = totalDistance' 0
    where
        totalDistance' :: Int -> [Int] -> Int
        totalDistance' d [] = d
        totalDistance' d (x:xs) = totalDistance' (d + distance d x) xs

part1 :: String -> Int
part1 = totalDistance . map colorNum

main :: IO ()
main = part1 . concat . lines <$> getContents >>= print
