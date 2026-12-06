import Data.List.Ordered
import Data.Maybe

data Button = Digit Int | Multiply Int | Divide Int | Replace Int Int | Oct | Bksp
    deriving Show

press :: Button -> Int -> Int
press (Digit d) n = appendDigit d n
press (Multiply d) n = n * d
press (Divide d) n = n `quot` d
press (Replace d d') n = fromDigits . replace d d' . decimalDigits $ n
press Oct n = fromDigits . octalDigits $ n
press Bksp n = n `quot` 10

pressMaybe :: Button -> Int -> Maybe Int
pressMaybe b n
    | n' <= 9999 = Just n'
    | otherwise = Nothing
    where n' = press b n

replace :: Eq a => a -> a -> [a] -> [a]
replace _ _ [] = []
replace x x' (y:xs) = (if y == x then x' else y):(replace x x' xs)

appendDigit :: Int -> Int -> Int
appendDigit d n  = n * 10 + d

base :: Int -> Int -> [Int]
base b 0 = [0]
base b n = base' b n
    where
        base' b 0 = []
        base' b n = let (d, m) = n `divMod` b in m:(base' b d)

decimalDigits :: Int -> [Int]
decimalDigits = base 10

octalDigits :: Int -> [Int]
octalDigits = base 8

fromDigits :: [Int] -> Int
fromDigits = foldr appendDigit 0

mashButtons :: [Button] -> Int -> [Int]
mashButtons bs n = mapMaybe (`pressMaybe` n) $ bs

allReachable :: [Button] -> [Int]
allReachable bs = allReachable' bs [0]
    where
        allReachable' :: [Button] -> [Int] -> [Int]
        allReachable' bs ns
            | ns == ns' = ns'
            | otherwise = allReachable' bs ns'
            where ns' = nubSort . (ns ++) . concatMap (mashButtons bs) $ ns

readButton :: String -> Button
readButton ('[':a:"]") = Digit (read (a:""))
readButton ('[':'*':a:"]") = Multiply (read (a:""))
readButton ('[':'/':a:"]") = Divide (read (a:""))
readButton ('[':a:'-':'>':b:"]") = Replace (read (a:"")) (read (b:""))
readButton "[oct]" = Oct
readButton "[bksp]" = Bksp
readButton x = error $ "invalid button " ++ x

readButtons :: String -> [Button]
readButtons = map readButton . words

main :: IO ()
main = do
    buttons <- readButtons <$> getContents
    print . sum . allReachable $ buttons
