parseInput :: String -> (String, Int, Int)
parseInput s = (seed, read from, read n)
    where [seed, from, n] = map (last . words) . lines $ s

passwords :: String -> [String]
passwords seed = passwords' seed 0
    where
        passwords' :: String -> Int -> [String]
        passwords' seed n = seed':passwords' seed' (n + 1)
            where seed' = (seed ++ (reverse . take (n + 1) . drop n $ seed))

password :: (String, Int, Int) -> String
password (seed, from, n) = take n . drop (from - 1) $ seed'
    where (seed':_) = dropWhile ((< (from + n - 1)) . length) . passwords $ seed

main :: IO ()
main = password . parseInput <$> getContents >>= print
