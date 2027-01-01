data Instruction = Hlf String | Tpl String | Inc String | Jmp Int | Jie String Int | Jio String Int deriving (Show)

-- (A, B, Pointer)
type State = (Int, Int, Int)

type Program = [Instruction]

solution :: String -> Int
solution content = sndOf3 . helper program $ (0, 0, 0)
  where
    program = map parse . lines $ content
    helper :: Program -> State -> State
    helper ps st
      | isHalt ps st = st
      | otherwise = helper ps (exec i st)
      where
        p = trdOf3 st
        i = ps !! p

isHalt :: Program -> State -> Bool
isHalt xs (_, _, p) = p < 0 || (p >= length xs)

exec :: Instruction -> State -> State
exec (Hlf "a") (a, b, p) = (a `div` 2, b, p + 1)
exec (Hlf "b") (a, b, p) = (a, b `div` 2, p + 1)
exec (Tpl "a") (a, b, p) = (a * 3, b, p + 1)
exec (Tpl "b") (a, b, p) = (a, b * 3, p + 1)
exec (Inc "a") (a, b, p) = (a + 1, b, p + 1)
exec (Inc "b") (a, b, p) = (a, b + 1, p + 1)
exec (Jmp offset) (a, b, p) = (a, b, p + offset)
exec (Jie "a" offset) (a, b, p)
  | even a = (a, b, p + offset)
  | otherwise = (a, b, p + 1)
exec (Jie "b" offset) (a, b, p)
  | even b = (a, b, p + offset)
  | otherwise = (a, b, p + 1)
exec (Jio "a" offset) (a, b, p)
  | a == 1 = (a, b, p + offset)
  | otherwise = (a, b, p + 1)
exec (Jio "b" offset) (a, b, p)
  | b == 1 = (a, b, p + offset)
  | otherwise = (a, b, p + 1)

parse :: String -> Instruction
parse ('h' : 'l' : 'f' : xs) = Hlf (trim xs)
parse ('t' : 'p' : 'l' : xs) = Tpl (trim xs)
parse ('i' : 'n' : 'c' : xs) = Inc (trim xs)
parse ('j' : 'm' : 'p' : xs) = Jmp (read . filter (/= '+') $ xs)
parse ('j' : 'i' : 'e' : xs) = Jie (trim . init $ reg) (read . filter (/= '+') $ off)
  where
    [reg, off] = words xs
parse ('j' : 'i' : 'o' : xs) = Jio (trim . init $ reg) (read . filter (/= '+') $ off)
  where
    [reg, off] = words xs

sndOf3 :: (a, b, c) -> b
sndOf3 (_, b, _) = b

trdOf3 :: (a, b, c) -> c
trdOf3 (_, _, c) = c

trim :: String -> String
trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

main :: IO ()
main = readFile "day23.dat" >>= print . solution
