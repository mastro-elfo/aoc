import Data.Bifunctor qualified
import Data.List (find)
import Data.Maybe (fromJust, isNothing)

type AuntSue =
  ( Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int,
    Maybe Int
  )

mfcsam :: AuntSue
mfcsam = (Nothing, Just 3, Just 7, Just 2, Just 3, Just 0, Just 0, Just 5, Just 3, Just 2, Just 1)

solution :: String -> Int
solution = auntSueIdx . fromJust . find (Main.compare mfcsam) . map parse . lines

compare :: AuntSue -> AuntSue -> Bool
compare
  (_, ch1, ca1, sa1, po1, ak1, vi1, go1, tr1, cr1, pe1)
  (_, ch2, ca2, sa2, po2, ak2, vi2, go2, tr2, cr2, pe2) =
    and
      . zipWith compareProperty [EQ, GT, EQ, LT, EQ, EQ, LT, GT, EQ, EQ]
      -- _1 is the mfcsam result, _2 is aunt sue from list
      -- To use the correct Ordering we zip them swapped
      $ zip [ch2, ca2, sa2, po2, ak2, vi2, go2, tr2, cr2, pe2] [ch1, ca1, sa1, po1, ak1, vi1, go1, tr1, cr1, pe1]

compareProperty :: (Eq a, Ord a) => Ordering -> (Maybe a, Maybe a) -> Bool
compareProperty cmp (Just a, Just b) = cmp == Prelude.compare a b
compareProperty _ _ = True

update :: AuntSue -> String -> Int -> AuntSue
update (idx, _, ca, sa, po, ak, vi, go, tr, cr, pe) "children" x = (idx, Just x, ca, sa, po, ak, vi, go, tr, cr, pe)
update (idx, ch, _, sa, po, ak, vi, go, tr, cr, pe) "cats" x = (idx, ch, Just x, sa, po, ak, vi, go, tr, cr, pe)
update (idx, ch, ca, _, po, ak, vi, go, tr, cr, pe) "samoyeds" x = (idx, ch, ca, Just x, po, ak, vi, go, tr, cr, pe)
update (idx, ch, ca, sa, _, ak, vi, go, tr, cr, pe) "pomeranians" x = (idx, ch, ca, sa, Just x, ak, vi, go, tr, cr, pe)
update (idx, ch, ca, sa, po, _, vi, go, tr, cr, pe) "akitas" x = (idx, ch, ca, sa, po, Just x, vi, go, tr, cr, pe)
update (idx, ch, ca, sa, po, ak, _, go, tr, cr, pe) "vizslas" x = (idx, ch, ca, sa, po, ak, Just x, go, tr, cr, pe)
update (idx, ch, ca, sa, po, ak, vi, _, tr, cr, pe) "goldfish" x = (idx, ch, ca, sa, po, ak, vi, Just x, tr, cr, pe)
update (idx, ch, ca, sa, po, ak, vi, go, _, cr, pe) "trees" x = (idx, ch, ca, sa, po, ak, vi, go, Just x, cr, pe)
update (idx, ch, ca, sa, po, ak, vi, go, tr, _, pe) "cars" x = (idx, ch, ca, sa, po, ak, vi, go, tr, Just x, pe)
update (idx, ch, ca, sa, po, ak, vi, go, tr, cr, _) "perfumes" x = (idx, ch, ca, sa, po, ak, vi, go, tr, cr, Just x)

auntSueIdx :: AuntSue -> Int
auntSueIdx (Just idx, _, _, _, _, _, _, _, _, _, _) = idx

parse :: String -> AuntSue
parse line =
  foldl
    (\a (b, c) -> update a b c)
    (Just . read . init $ idx, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
    . map (Data.Bifunctor.bimap init (read . uncomma))
    . toPairs
    $ xs
  where
    (_ : idx : xs) = words line

uncomma :: String -> String
uncomma = filter (/= ',')

toPairs :: [a] -> [(a, a)]
toPairs [] = []
toPairs (a : b : xs) = (a, b) : toPairs xs

main :: IO ()
main = readFile "day16.dat" >>= print . solution
