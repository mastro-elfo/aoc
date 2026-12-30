import Data.List (sortBy)
import Data.Maybe (catMaybes)
import Data.Ord (Down (Down), comparing)

type Item = (Int, Int, Int)

weapons :: [Maybe Item]
weapons =
  map
    Just
    [ (8, 4, 0),
      (10, 5, 0),
      (25, 6, 0),
      (40, 7, 0),
      (74, 8, 0)
    ]

armors :: [Maybe Item]
armors =
  Nothing
    : map
      Just
      [ (13, 0, 1),
        (31, 0, 2),
        (53, 0, 3),
        (75, 0, 4),
        (102, 0, 5)
      ]

rings :: [Maybe Item]
rings =
  Nothing
    : map
      Just
      [ (25, 1, 0),
        (50, 2, 0),
        (100, 3, 0),
        (20, 0, 1),
        (40, 0, 2),
        (80, 0, 3)
      ]

type Inventory = [Maybe Item]

type Warrior = (Int, Int, Int, Inventory)

solution :: String -> Int
solution content =
  (!! 0)
    . sortBy (comparing Data.Ord.Down)
    . map (inventoryCost . fst)
    . filter
      (\(w, _) -> isDead w)
    . map
      ((\w -> fight (w, boss)) . levelUp (100, 0, 0, []))
    $ [[w, a, r1, r2] | w <- weapons, a <- armors, r1 <- rings, r2 <- Nothing : filter (/= r1) rings]
  where
    boss = parse content

levelUp :: Warrior -> Inventory -> Warrior
levelUp w [] = w
levelUp w (Nothing : xs) = levelUp w xs
levelUp (h, d, a, i) (Just (c1, d1, a1) : xs) = levelUp (h, d + d1, a + a1, Just (c1, d1, a1) : i) xs

fight :: (Warrior, Warrior) -> (Warrior, Warrior)
fight (w1, w2)
  | isDead o2 = (w1, o2)
  | isDead o1 = (o1, o2)
  | otherwise = fight (o1, o2)
  where
    o1 = hit o2 w1
    o2 = hit w1 w2

hit :: Warrior -> Warrior -> Warrior
hit (_, d1, _, _) (h2, d2, a2, i2) = (h2 - max 1 (d1 - a2), d2, a2, i2)

isDead :: Warrior -> Bool
isDead (h, _, _, _) = h <= 0

inventoryCost :: Warrior -> Int
inventoryCost (_, _, _, xs) = sum . map itemCost . catMaybes $ xs

itemCost :: Item -> Int
itemCost (c, _, _) = c

parse :: String -> Warrior
parse content = (read hp, read damage, read armor, [])
  where
    [line1, line2, line3] = lines content
    [_, _, hp] = words line1
    [_, damage] = words line2
    [_, armor] = words line3

main :: IO ()
main = readFile "day21.dat" >>= print . solution
