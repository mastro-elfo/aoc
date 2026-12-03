import Data.List

type Tree = (Float, Float)

solution :: String -> Int
solution content = length . unique . filter (all (`elem` forest)) . squares $ forest
  where
    forest = parse content

unique :: (Eq a) => [a] -> [a]
unique [] = []
unique (x : xs)
  | x `elem` xs = unique xs
  | otherwise = x : unique xs

squares :: [Tree] -> [[Tree]]
squares [] = []
squares ((row1, col1) : forest) =
  [ sort
      [ (row1, col1),
        (row2, col2),
        ((row1 + row2) / 2 - (col2 - col1) / 2, (col1 + col2) / 2 + (row2 - row1) / 2),
        ((row1 + row2) / 2 + (col2 - col1) / 2, (col1 + col2) / 2 - (row2 - row1) / 2)
      ]
  | (row2, col2) <- forest
  ]
    ++ squares forest

parse :: String -> [Tree]
parse xs = helper (zip [0 ..] (lines xs))
  where
    helper :: [(Int, String)] -> [Tree]
    helper [] = []
    helper ((rowIndex, row) : xs) = [(fromIntegral rowIndex, colIndex) | (colIndex, col) <- zip [0 ..] row, col == '#'] ++ helper xs

main :: IO ()
main = do readFile "day03.dat" >>= print . solution
