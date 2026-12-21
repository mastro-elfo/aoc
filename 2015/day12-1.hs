solution :: String -> Int
solution = sum . parse

parse :: String -> [Int]
parse "" = []
parse xs
  | null cur = parse rst
  | otherwise = read cur : parse rst
  where
    sub = dropWhile (not . (`elem` "0123456789-")) xs
    cur = takeWhile (`elem` "0123456789-") sub
    rst = drop (length cur) sub

main :: IO ()
main = readFile "day12.dat" >>= print . solution
