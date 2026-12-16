import Data.List (compareLength, intersect, nub)
import Data.Map qualified as Map
import Data.Maybe (fromJust)
import Data.Text (pack, splitOn, unpack)
import Debug.Trace (trace)
import GHC.Exts.Heap qualified as Map

type LightMap = Map.Map String [String]

type Coords = (Int, Int)

type Node = (String, Coords)

type Radius = Int

n1 :: (String, Coords)
n1 = ("1", (47, 30))

n2 :: (String, Coords)
n2 = ("2", (29, 59))

n3 :: (String, Coords)
n3 = ("3", (56, 35))

solution :: String -> String
solution = pretty . helper . foldl parse Map.empty . lines
  where
    helper mp = helper2 mp (intersection mp n1 n2 n3 "2026")
    helper2 mp int =
      (!! 0)
        . fastFoldl (\acc (k, ck : _) -> acc `intersect` circumference ck (distance mp k "2026")) int
        . filter ((== EQ) . (`compareLength` 1) . snd)
        . map (\k -> (k, intersection mp n1 n2 n3 k))
        $ Map.keys mp

    -- This function exits as soon as the accumulator contains only one result (i.e. the solution)
    fastFoldl _ [x] _ = [x]
    fastFoldl _ acc [] = acc
    fastFoldl f acc (x : xs) = fastFoldl f (f acc x) xs

pretty :: Coords -> String
pretty (row, col) = show row ++ "," ++ show col

intersection :: LightMap -> Node -> Node -> Node -> String -> [Coords]
intersection mp (id1, c1) (id2, c2) (id3, c3) target =
  circumference c1 (distance mp id1 target)
    `intersect` circumference c2 (distance mp id2 target)
    `intersect` circumference c3 (distance mp id3 target)

distance :: LightMap -> String -> String -> Int
distance mp start target
  | start == target = 0
  | otherwise = helper target [start] (fromJust $ Map.lookup start mp) 1
  where
    helper target visited frontier step
      | target `elem` frontier = step
      | otherwise = helper target (visited ++ frontier) (nub $ [x | f <- frontier, x <- fromJust $ Map.lookup f mp, x `notElem` visited]) (step + 1)

circumference :: Coords -> Radius -> [Coords]
circumference center 0 = [center]
circumference (row, col) radius =
  [(row - radius + d, col + d) | d <- [0 .. (radius - 1)]]
    ++ [(row + d, col + radius - d) | d <- [0 .. (radius - 1)]]
    ++ [(row + radius - d, col - d) | d <- [0 .. (radius - 1)]]
    ++ [(row - d, col - radius + d) | d <- [0 .. (radius - 1)]]

parse :: LightMap -> String -> LightMap
parse mp line = Map.unionWith (++) mp (Map.fromList ((leftKey, rightKeys) : [(key, [leftKey]) | key <- rightKeys]))
  where
    [left, right] = splitOn (pack "-") (pack line)
    leftKey = unpack left
    rightKeys = map unpack . splitOn (pack ",") $ right

main :: IO ()
main = readFile "day06.dat" >>= print . solution
