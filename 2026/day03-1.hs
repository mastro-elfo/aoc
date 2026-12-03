type Tree = (Int, Int)

solution :: String -> Int
solution = length . filter id . squares . parse

squares :: [Tree] -> [Bool]
squares forest =
  [ (row1 + col2 - col1, col1) `elem` forest && (row2 + col2 - col1, col2) `elem` forest
  | ((row1, col1), (row2, col2)) <-
      [ (tree1, tree2) | tree1 <- forest, tree2 <- forest, tree1 /= tree2, fst tree1 == fst tree2, snd tree1 > snd tree2
      ]
  ]

parse :: String -> [Tree]
parse xs = helper (zip [0 ..] (lines xs))
  where
    helper :: [(Int, String)] -> [Tree]
    helper [] = []
    helper ((rowIndex, row) : xs) = [(rowIndex, colIndex) | (colIndex, col) <- zip [0 ..] row, col == '#'] ++ helper xs

main :: IO ()
main = do readFile "day03.dat" >>= print . solution
