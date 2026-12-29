import Data.List (find)
import Data.Maybe (fromJust)

solution :: String -> Int
solution content = fromJust . find ((>= target) . deliver) $ [1 .. target]
  where
    target = (`div` 10) . read $ content

deliver :: Int -> Int
deliver n =
  sum
    . concatMap (\k -> [k, n `div` k])
    . filter ((== 0) . (n `mod`))
    $ [1 .. (floor . sqrt . fromIntegral $ n)]

main :: IO ()
main = readFile "day20.dat" >>= print . solution
