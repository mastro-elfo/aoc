import Data.List (elemIndex)
import Data.Maybe (fromJust)

solution :: String -> Int
solution content = sum (zipWith distance ("r" ++ content) content)

distance :: Char -> Char -> Int
distance c1 c2
  | c1 == c2 = 6
  | i1 < i2 = i2 - i1
  | otherwise = 6 - i1 + i2
  where
    i1 = fromJust $ elemIndex c1 "roygbv"
    i2 = fromJust $ elemIndex c2 "roygbv"

main :: IO ()
main = do readFile "day02.dat" >>= print . solution
