import Data.List (compareLength, nub)
import Data.Maybe (fromJust)
import GHC.Internal.Numeric (readOct)

data Button = Bksp | Mult Int | Divi Int | Repl Char Char | Octa | Nume Char

solution :: String -> Int
solution = sum . nub . map (foldl push 0) . prods 3 . map parse . words

push :: Int -> Button -> Int
push n Bksp = choose (read . init . show $ n) 0 (compareLength (show n) 1 == GT)
push n Octa = oct n
push n (Mult x) = n * x
push n (Divi x) = n `div` x
push n (Repl x y) = read . map (repl x y) . show $ n
push n (Nume x) = choose (read [x]) (read $ show n ++ [x]) (n == 0)

choose :: a -> a -> Bool -> a
choose a _ True = a
choose _ a False = a

repl :: (Eq a) => a -> a -> a -> a
repl a b c
  | c == a = b
  | otherwise = c

oct :: Int -> Int
oct 0 = 0
oct n = (n `mod` 8) + 10 * oct (n `div` 8)

prods :: Int -> [a] -> [[a]]
prods 0 _ = []
prods 1 xs = map (: []) xs
prods n xs = concatMap (\x -> map (x :) (prods (n - 1) xs)) xs

parse :: String -> Button
parse (_ : 'b' : _) = Bksp
parse (_ : '*' : x : _) = Mult (read [x])
parse (_ : '/' : x : _) = Divi (read [x])
parse (_ : l : '-' : '>' : r : _) = Repl l r
parse (_ : 'o' : _) = Octa
parse (_ : x : _) = Nume x

main :: IO ()
main = do readFile "day05.dat" >>= print . solution
