type Speed = Int

type FlyTime = Int

type RestTime = Int

type Reindeer = (Speed, FlyTime, RestTime)

timeout :: Int
timeout = 2503

solution :: String -> Int
solution = maximum . map (race timeout . parse) . lines

race :: Int -> Reindeer -> Int
race to (speed, flytime, resttime) = periods * flytime * speed + min reminder flytime * speed
  where
    reminder = to - periods * (flytime + resttime)
    periods = to `div` (flytime + resttime)

parse :: String -> Reindeer
parse line = (read speed, read flytime, read resttime)
  where
    [_, _, _, speed, _, _, flytime, _, _, _, _, _, _, resttime, _] = words line

main :: IO ()
main = readFile "day14.dat" >>= print . solution
