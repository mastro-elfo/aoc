import Data.List (isPrefixOf, nub)

solution :: String -> Int
solution content = length . nub . concatMap (doReplace molecule) $ replacements
  where
    replacements = map parseReplacement . takeWhile (not . null) . lines $ content
    (_ : molecule : _) = dropWhile (not . null) . lines $ content

doReplace :: String -> (String, String) -> [String]
doReplace mol ru = map concat $ helper ru mol
  where
    helper _ "" = []
    helper (fr, to) mol
      | fr `isPrefixOf` mol = [to ++ drop (length fr) mol] : map (take 1 mol :) (helper (fr, to) (drop 1 mol))
      | otherwise = map (take 1 mol :) (helper (fr, to) (drop 1 mol))

parseReplacement :: String -> (String, String)
parseReplacement line = (left, right)
  where
    [left, _, right] = words line

main :: IO ()
main = readFile "day19.dat" >>= print . solution
