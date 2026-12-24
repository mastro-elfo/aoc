-- (Capacity, Durability, Flavor, Texture)
type Ingredient = (Int, Int, Int, Int)

solution :: String -> Int
solution content =
  maximum
    . map (score . foldl sumIs (0, 0, 0, 0) . zipWith pour is)
    . spoons
    . length
    $ is
  where
    is = map parse . lines $ content

score :: Ingredient -> Int
score (c, d, f, t) = max 0 c * max 0 d * max 0 f * max 0 t

sumIs :: Ingredient -> Ingredient -> Ingredient
sumIs (c1, d1, f1, t1) (c2, d2, f2, t2) = (c1 + c2, d1 + d2, f1 + f2, t1 + t2)

pour :: Ingredient -> Int -> Ingredient
pour (c, d, f, t) q = (c * q, d * q, f * q, t * q)

spoons :: Int -> [[Int]]
spoons n = map (\xs -> map (\(a, b) -> b - a) . zipDelta $ (0 : xs ++ [100])) $ helper 0 (n - 1)
  where
    helper :: Int -> Int -> [[Int]]
    helper mx 1 = [[y] | y <- [mx .. 100]]
    helper mx n = concatMap (\y -> map (y :) (helper y (n - 1))) [mx .. 100]

zipDelta :: [a] -> [(a, a)]
zipDelta xs = zip xs (drop 1 xs)

parse :: String -> Ingredient
parse line = (read . init $ capacity, read . init $ durability, read . init $ flavor, read . init $ texture)
  where
    [_, _, capacity, _, durability, _, flavor, _, texture, _, _] = words line

main :: IO ()
main = readFile "day15.dat" >>= print . solution
