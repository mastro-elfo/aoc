import Data.List (compareLength)

type State = (String, Int, Int)

solution :: String -> String
solution = extract . extend . parse

extract :: State -> String
extract (seed, start, lngth) = take lngth . drop (start - 1) $ seed

extend :: State -> State
extend = helper 1
  where
    helper n (seed, start, lngth)
      | (>= EQ) . (seed `compareLength`) $ (start + lngth) = (seed, start, lngth)
      | otherwise = helper (n + 1) (seed ++ (reverse . take n . drop (n - 1) $ seed), start, lngth)

parse :: String -> State
parse content = (seed, read start, read lngth)
  where
    [l1, l2, l3] = lines content
    [_, seed] = words l1
    [_, _, start] = words l2
    [_, _, lngth] = words l3

main :: IO ()
main = readFile "day08.dat" >>= print . solution
