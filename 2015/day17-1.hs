import Data.List (sort, subsequences)

solution :: String -> Int
solution = length . filter ((== 150) . sum) . subsequences . map read . lines

main :: IO ()
main = readFile "day17.dat" >>= print . solution
