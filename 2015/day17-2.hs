import Data.Function (on)
import Data.List (sortBy, subsequences)

solution :: String -> Int
solution =
  length
    . (\xs -> filter (\x -> length (head xs) == length x) xs)
    . sortBy (compare `on` length)
    . filter ((== 150) . sum)
    . subsequences
    . map read
    . lines

main :: IO ()
main = readFile "day17.dat" >>= print . solution
