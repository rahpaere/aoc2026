import Data.List
import Data.List.Ordered
import Data.Maybe

legible :: (a, Char) -> Bool
legible (_, '?') = False
legible _ = True

valid :: Int -> String -> Bool
valid n = isSortedBy (<) . map fst . nubSort . filter legible . zip (cycle [0..n-1])

bestLength :: String -> Int
bestLength s = fromJust . listToMaybe . dropWhile (not . (flip valid) s) $ [1..]

part2 :: String -> Int
part2 = bestLength . concat . lines

main :: IO ()
main = part2 <$> getContents >>= print
