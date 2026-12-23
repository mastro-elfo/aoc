import Data.Function (on)
import Data.List (maximumBy)

-- (Speed, Fly time, Rest time)
type Reindeer = (Int, Int, Int)

-- (Reindeer, Time to fly, Time to rest, Distance, Points)
type ReindeerState = (Reindeer, Int, Int, Int, Int)

timeout :: Int
timeout = 2503

solution :: String -> Int
solution =
  getPoints
    . maximumBy (compare `on` getPoints)
    . race timeout
    . map parse
    . lines

race :: Int -> [ReindeerState] -> [ReindeerState]
race 0 rs = rs
race to reindeers = race (to - 1) $ map (earnIfLeader leadDistance) afterOneSec
  where
    afterOneSec = map runOneSec reindeers
    leadDistance = maximum . map getDistance $ afterOneSec

runOneSec :: ReindeerState -> ReindeerState
runOneSec ((speed, flytime, resttime), 0, 0, distance, points) =
  ((speed, flytime, resttime), flytime - 1, resttime, distance + speed, points)
runOneSec ((speed, flytime, resttime), 0, timetorest, distance, points) =
  ((speed, flytime, resttime), 0, timetorest - 1, distance, points)
runOneSec ((speed, flytime, resttime), timetofly, timetorest, distance, points) =
  ((speed, flytime, resttime), timetofly - 1, timetorest, distance + speed, points)

getPoints :: ReindeerState -> Int
getPoints (_, _, _, _, x) = x

getDistance :: ReindeerState -> Int
getDistance (_, _, _, x, _) = x

earnIfLeader :: Int -> ReindeerState -> ReindeerState
earnIfLeader leadDistance (r, ttf, ttr, distance, pts)
  | leadDistance == distance = (r, ttf, ttr, distance, pts + 1)
  | otherwise = (r, ttf, ttr, distance, pts)

parse :: String -> ReindeerState
parse line = ((read speed, read flytime, read resttime), read flytime, read resttime, 0, 0)
  where
    [_, _, _, speed, _, _, flytime, _, _, _, _, _, _, resttime, _] = words line

main :: IO ()
main = readFile "day14.dat" >>= print . solution
