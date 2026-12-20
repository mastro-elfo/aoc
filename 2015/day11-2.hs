import Data.List (elemIndex)
import Data.Maybe (fromJust)

alphabet = "abcdefghijklmnopqrstuvwxyz"

solution :: String -> String
solution = reverse . helper . helper . reverse
  where
    helper content
      | rule1 candidate && rule2 candidate && rule3 candidate = candidate
      | otherwise = helper candidate
      where
        candidate = fastIncrement content

rule1 :: String -> Bool
rule1 "" = False
rule1 (_ : "") = False
rule1 (_ : _ : "") = False
rule1 (x : y : z : xs) =
  all
    ((fromJust $ elemIndex x alphabet) ==)
    [ (+ 1) . fromJust $ elemIndex y alphabet,
      (+ 2) . fromJust $ elemIndex z alphabet
    ]
    || rule1 (y : z : xs)

rule2 :: String -> Bool
rule2 "" = True
rule2 ('i' : _) = False
rule2 ('o' : _) = False
rule2 ('l' : _) = False
rule2 (x : xs) = rule2 xs

rule3 :: String -> Bool
rule3 "" = False
rule3 (_ : "") = False
rule3 (_ : _ : "") = False
rule3 (_ : _ : _ : "") = False
rule3 (x : y : xs)
  | x == y = helper x xs
  | otherwise = rule3 (y : xs)
  where
    helper _ "" = False
    helper _ (_ : "") = False
    helper x (a : b : xs)
      | a == b && a /= x = True
      | otherwise = helper x (b : xs)

fastIncrement :: String -> String
fastIncrement xs
  | not . rule2 . drop 1 $ xs =
      replicate (length . takeWhile (not . (`elem` "iol")) $ xs) 'a'
        ++ (increment . dropWhile (not . (`elem` "iol")) $ xs)
  | not . rule1 $ xs = helper xs
  | otherwise = increment xs
  where
    helper (c : b : a : ys)
      | a == 'x' && b < 'y' = "ayx" ++ ys
      | a == 'x' && b == 'y' && c < 'z' = "zyx" ++ ys
      | a == 'x' && b == 'z' = "aay" ++ ys
      | a == 'y' && b < 'z' = "azy" ++ ys
      | a == 'y' && b == 'z' = "aaz" ++ ys
      | a == 'z' = increment $ "zzz" ++ ys
      | a < 'x' && b < a = 'a' : succ a : a : ys
      | a < 'x' && b == succ a && c < b = succ b : b : a : ys
      | a < 'x' && b == succ a && c > b = 'a' : 'a' : succ a : ys
      | a < 'x' && b > succ a = 'a' : 'a' : succ a : ys
      | otherwise = increment (c : b : a : ys)

increment :: String -> String
increment = helper True
  where
    helper False "" = ""
    helper True "" = "a"
    helper False xs = xs
    helper True ('z' : xs) = 'a' : helper True xs
    helper True (x : xs) = (fromJust . lookup x $ zip alphabet (drop 1 alphabet)) : helper False xs

main :: IO ()
main = readFile "day11.dat" >>= print . solution
