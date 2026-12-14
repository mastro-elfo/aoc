import Data.List (find, nub)
import Data.Maybe (fromJust, fromMaybe, isJust)

solution :: String -> Int
solution = sum . map instruction . lines

instruction :: String -> Int
instruction line
  | colors < 2 = 1
  | otherwise = length $ fromMaybe line match
  where
    colors = length . filter (/= '?') . nub $ line
    match = find (isMatch line) . concatMap (prods "roygbv") $ [colors .. (length line - 1)]

prods :: [a] -> Int -> [[a]]
prods _ 0 = []
prods xs 1 = map (: []) xs
prods xs n = concatMap (\x -> map (x :) (prods xs (n - 1))) xs

isMatch :: String -> String -> Bool
isMatch line sequence = all (\(a, b) -> a == '?' || a == b) $ zip line (cycle sequence)

main :: IO ()
main = do readFile "day04.dat" >>= print . solution
