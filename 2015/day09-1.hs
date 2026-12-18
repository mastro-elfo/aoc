import Data.List (nub, permutations)
import Data.Maybe (fromJust)

type Distance = ((String, String), Int)

solution :: String -> Int
solution content =
  minimum . map (total ds . zipd) . permutations $ ns
  where
    ds = concatMap parse . lines $ content
    ns = nub . map (fst . fst) $ ds

zipd :: [b] -> [(b, b)]
zipd xs = zip xs (drop 1 xs)

total :: [Distance] -> [(String, String)] -> Int
total ds = sum . map (fromJust . flip lookup ds)

parse :: String -> [Distance]
parse line = [((from, to), read dist), ((to, from), read dist)]
  where
    [from, _, to, _, dist] = words line

main :: IO ()
main = readFile "day09.dat" >>= print . solution
