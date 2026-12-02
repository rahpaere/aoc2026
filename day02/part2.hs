import Data.List
import Data.Maybe

colors = "roygbv"

fromColor :: Char -> Int
fromColor = fromJust . (`elemIndex` colors)

toColor :: Int -> Char
toColor = (colors !!)

distance :: Int -> Int -> Int
distance x y = m - ((x - y) `mod` m)
    where m = length colors

totalDistance :: [Int] -> Int
totalDistance = totalDistance' 0
    where
        totalDistance' :: Int -> [Int] -> Int
        totalDistance' d [] = d
        totalDistance' d (x:xs) = totalDistance' (d + distance d x) xs

maximizeDistance :: [Int] -> [Int]
maximizeDistance = sortOn ((`mod` 6) . negate)

part2 :: String -> Int
part2 = totalDistance . maximizeDistance . map fromColor

main :: IO ()
main = part2 . concat . lines <$> getContents >>= print
