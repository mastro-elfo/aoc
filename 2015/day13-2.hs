import Data.List (nub, permutations)
import Data.Maybe (catMaybes)

type Rule = ((String, String), Int)

solution :: String -> Int
solution content = maximum . map (totalHappiness rules) . permutations $ names
  where
    rules = map parse . lines $ content
    -- The asterisk here represents you, a name that doesn't appear in the list of rules thus
    -- evaluating `oneHappiness` gives back `Nothing` and it's filtered out by `catMaybes`
    names = "*" : (nub . map (fst . fst) $ rules)

totalHappiness :: [Rule] -> [String] -> Int
totalHappiness rules names = sum . map (oneHappiness rules) $ zipNeighbors names

oneHappiness :: [Rule] -> (String, String, String) -> Int
oneHappiness rules (name, left, right) = sum . catMaybes $ [lookup (name, left) rules, lookup (name, right) rules]

zipNeighbors :: [String] -> [(String, String, String)]
zipNeighbors names = zip3 names (drop 1 names ++ take 1 names) (last names : init names)

parse :: String -> Rule
parse line = ((name, init other), read happy * gainOrLose gl)
  where
    [name, _, gl, happy, _, _, _, _, _, _, other] = words line

gainOrLose :: String -> Int
gainOrLose "gain" = 1
gainOrLose _ = -1

main :: IO ()
main = readFile "day13.dat" >>= print . solution
