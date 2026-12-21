-- 83491 is too high

import Data.List (isPrefixOf)

solution :: String -> Int
solution = sum . parse . parseJson

parse :: String -> [Int]
parse "" = []
parse xs
  | null cur = parse rst
  | otherwise = read cur : parse rst
  where
    sub = dropWhile (not . (`elem` "0123456789-")) xs
    cur = takeWhile (`elem` "0123456789-") sub
    rst = drop (length cur) sub

parseJson :: String -> String
parseJson "" = ""
parseJson ('{' : xs) = obj ++ parseJson ys
  where
    (obj, ys) = parseObject "" False xs
parseJson (x : xs) = x : parseJson xs

parseObject :: String -> Bool -> String -> (String, String)
parseObject _ True "" = ("", "")
parseObject acc False "" = (acc, "")
parseObject _ True ('}' : xs) = ("", xs)
parseObject acc False ('}' : xs) = (acc, xs)
parseObject _ True ('{' : xs) = parseObject "" True ys
  where
    (_, ys) = parseObject "" True xs
parseObject acc False ('{' : xs) = parseObject (acc ++ obj) False ys
  where
    (obj, ys) = parseObject "" False xs
parseObject _ True (x : xs) = parseObject "" True xs
parseObject acc False (x : xs)
  | ":\"red\"" `isPrefixOf` xs = parseObject "" True xs
  | otherwise = parseObject (acc ++ [x]) False xs

main :: IO ()
main = readFile "day12.dat" >>= print . solution
