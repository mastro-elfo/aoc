import Data.List (compareLength)

type State = (String, Int, Int)

bias :: Int
bias = 100_000_000_000_000

solution :: String -> String
solution content = map (rollback seed) [(start + bias) .. (start + bias + lngth - 1)]
  where
    (seed, start, lngth) = parse content

rollback :: String -> Int -> Char
rollback seed current
  | (== LT) . (`compareLength` current) $ seed = rollback seed (intervalStep + intervalLength - current)
  | otherwise = seed !! (current - 1)
  where
    intervalStep = ceiling ((-1.0 + (sqrt . fromIntegral $ (1 + 8 * (current - length seed)))) / 2)
    intervalLength = length seed + intervalStep * (intervalStep + 1) `div` 2

parse :: String -> State
parse content = (seed, read start, read lngth)
  where
    [l1, l2, l3] = lines content
    [_, seed] = words l1
    [_, _, start] = words l2
    [_, _, lngth] = words l3

main :: IO ()
main = readFile "day08.dat" >>= print . solution
