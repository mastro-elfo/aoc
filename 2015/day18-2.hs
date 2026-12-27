import Data.Map qualified as Map
import Data.Maybe (fromJust)

type Coords = (Int, Int)

type Grid = Map.Map Coords Bool

size :: Int
size = 100

solution :: String -> Int
solution = length . Map.filter id . recur 100 step . parse

step :: Grid -> Grid
step grid =
  foldl
    (\acc key -> Map.insert key (toggle grid key) acc)
    grid
    [(r, c) | r <- [0 .. (size - 1)], c <- [0 .. (size - 1)]]

toggle :: Grid -> Coords -> Bool
toggle grid key
  | key `elem` [(0, 0), (0, size - 1), (size - 1, 0), (size - 1, size - 1)] = True
  | fromJust $ Map.lookup key grid = neighborsOn == 2 || neighborsOn == 3
  | otherwise = neighborsOn == 3
  where
    neighborsOn = length . filter (\cur -> fromJust $ Map.lookup cur grid) . neighbors $ key

neighbors :: Coords -> [Coords]
neighbors (r, c) =
  filter
    (\(x, y) -> 0 <= x && x < size && 0 <= y && y < size)
    [ (r - 1, c - 1),
      (r - 1, c),
      (r - 1, c + 1),
      (r, c - 1),
      (r, c + 1),
      (r + 1, c - 1),
      (r + 1, c),
      (r + 1, c + 1)
    ]

recur :: Int -> (a -> a) -> a -> a
recur 0 _ a = a
recur n f a = recur (n - 1) f (f a)

parse :: String -> Grid
parse content =
  Map.union (Map.fromList [((0, 0), True), ((0, size - 1), True), ((size - 1, 0), True), ((size - 1, size - 1), True)])
    . foldl
      (\acc (row, cur) -> foldl (\ac (col, cu) -> Map.insert (row, col) (cu == '#') ac) acc $ zip [0 ..] cur)
      Map.empty
    $ zip [0 ..] (lines content)

main :: IO ()
main = readFile "day18.dat" >>= print . solution
