{- HLINT ignore "Use tuple-section" -}
import Data.List (find, isPrefixOf, nub)
import Data.Maybe (fromJust, fromMaybe)

solution :: String -> Int
solution = instruction . filter (/= '\n')

dedup :: (a -> a -> a) -> (a -> a)
dedup f x = f x x

instruction :: String -> Int
instruction line
  | colors < 2 = 1
  | otherwise = match
  where
    colors = length . filter (/= '?') . nub $ line
    match =
      fst
        . fromJust
        . find (\(l, b) -> isMatch line b)
        . concatMap
          ( (\(l, b) -> map (\s -> (l, create b s)) (prods "roygbv" (length . filter (== '?') $ b)))
              . (\l -> (l, fillOnePeriod line l))
          )
        . filter (isValidPeriod line)
        $ [colors .. (length line - 1)]

create :: String -> String -> String
create xs [] = xs
create [] _ = []
create ('?' : xs) (y : ys) = y : create xs ys
create (x : xs) ys = x : create xs ys

isValidPeriod :: String -> Int -> Bool
isValidPeriod line len = isMatch (drop len line) (take len line)

fillOnePeriod :: String -> Int -> String
fillOnePeriod line len = helper (take len line) (drop len line)
  where
    helper :: String -> String -> String
    helper xs [] = xs
    helper xs ys =
      helper
        (zipWith (\a b -> t (a == '?') b a) xs (ys ++ repeat '?'))
        (drop (length xs) ys)

isMatch :: String -> String -> Bool
isMatch line sequence = all (\(x, y) -> x == '?' || y == '?' || x == y) $ zip line (cycle sequence)

t :: Bool -> a -> a -> a
t True a _ = a
t False _ b = b

prods :: [a] -> Int -> [[a]]
prods _ 0 = []
prods xs 1 = map (: []) xs
prods xs n = concatMap (\x -> map (x :) (prods xs (n - 1))) xs

main :: IO ()
main = readFile "day04.dat" >>= print . solution
