-- START

import Data.List (compareLength, notElem)
import Data.Map qualified as Map
import Data.Text (pack, splitOn, unpack)

type LightMap = Map.Map String [String]

solution :: String -> String
solution = grind . corners . foldl parse Map.empty . lines

grind :: (LightMap, LightMap) -> String
grind (mp, np)
  | Map.size mp == 1 = (!! 0) . Map.keys $ mp
  | otherwise =
      grind
        ( Map.difference mp np,
          Map.filterWithKey (\k _ -> k `elem` Map.foldr (++) [] np) mp
        )

corners :: LightMap -> (LightMap, LightMap)
corners mp = (mp, Map.filter hasTwoLinks mp)

hasTwoLinks :: [a] -> Bool
hasTwoLinks = (== EQ) . (`compareLength` 2)

parse :: LightMap -> String -> LightMap
parse mp line = Map.unionWith (++) mp (Map.fromList ((leftKey, rightKeys) : [(key, [leftKey]) | key <- rightKeys]))
  where
    [left, right] = splitOn (pack "-") (pack line)
    leftKey = unpack left
    rightKeys = map unpack . splitOn (pack ",") $ right

main :: IO ()
main = readFile "day06.dat" >>= print . solution
