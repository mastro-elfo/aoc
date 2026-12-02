import Data.Function (on)
import Data.List (sort, sortBy)
import Data.Map (Map, empty, insert, member, toList, (!))

type Crate = Map String Int

solution :: String -> Int
solution = product . map (read . fst) . take 3 . sortBy (flip compare `on` snd) . toList . count empty . lines

count :: Crate -> [String] -> Crate
count m [] = m
count m (x : xs)
  | member x m = count (insert x ((m ! x) + 1) m) xs
  | otherwise = count (insert x 1 m) xs

main :: IO ()
main = do readFile "day01.dat" >>= print . solution
