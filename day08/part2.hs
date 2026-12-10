offset :: Int
offset = 100000000000000

passChar :: String -> Int -> Char
passChar seed i
    | i < length seed = seed !! i
    | otherwise = passChar seed j
    where
        i' = i - length seed
        g = floor $ sqrt (2 * (fromIntegral i') + 0.25) - 0.5
        j = 2 * g + (g * (g + 1) `quot` 2) - i'

parseInput :: String -> (String, Int, Int)
parseInput s = (seed, offset + read from, read n)
    where [seed, from, n] = map (last . words) . lines $ s

password :: (String, Int, Int) -> String
password (seed, from, n) = map (passChar seed) $ take n [(from - 1)..]

main :: IO ()
main = password . parseInput <$> getContents >>= print
