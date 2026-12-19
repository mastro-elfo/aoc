import Data.List (group, uncons)
import Data.Maybe (fromJust)
import Distribution.Simple.Utils (safeHead)

solution :: String -> Int
solution = length . recur 50 lookAndSay

recur :: Int -> (a -> a) -> a -> a
recur 0 _ a = a
recur n f a = recur (n - 1) f (f a)

lookAndSay :: String -> String
lookAndSay = concatMap (\x -> (show . length $ x) ++ take 1 x) . group

main :: IO ()
main = readFile "day10.dat" >>= print . solution
