import Data.Function (on)
import Data.List (minimumBy, sortBy)
import Data.Ord (Down (Down), comparing)

type Packages = [Int]

solution :: String -> Int
solution content =
  product
    . minimumBy (compare `on` length)
    . sortBy (compare `on` product)
    . filter (\used -> not . null . sortFirstGroup balance . filter (`notElem` used) $ pcks)
    . sortFirstGroup balance
    $ pcks
  where
    pcks = (sortBy (comparing Data.Ord.Down) . parse) content
    balance = sum pcks `div` 4

sortFirstGroup :: Int -> Packages -> [Packages]
sortFirstGroup bal ps = helper bal ps []
  where
    helper _ [] cu = []
    helper bal (x : xs) cu
      | x == bal = (x : cu) : helper bal xs cu
      | x > bal = helper bal xs cu
      | otherwise = helper (bal - x) xs (x : cu) ++ helper bal xs cu

parse :: String -> Packages
parse = map read . lines

main :: IO ()
main = readFile "day24.dat" >>= print . solution
