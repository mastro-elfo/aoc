import Data.Function (on)
import Data.List (minimumBy)

-- (Hp, Damage, Poison)
type Boss = (Int, Int, Int)

-- (Hp, Mana, Shield, Recharge)
type Player = (Int, Int, Int, Int)

-- (Player, Boss, Consumed mana)
type State = (Player, Boss, Int)

solution :: String -> Int
solution content = helper [(player, boss, 0)]
  where
    boss = parse content
    player :: Player
    player = (50, 500, 0, 0)
    helper xs
      | null alive = -1
      | null won =
          helper
            . map (hit . startTurn)
            . concatMap
              ((\s -> map ($ s) [castMissile, castDrain, castShield, castPoison, castRecharge]) . startTurn)
            . filter isPlayerAlive
            . map startPlayerTurn
            $ alive
      | otherwise = manaSpent . minimumBy (compare `on` manaSpent) $ won
      where
        alive = filter isPlayerAlive xs
        won = filter isBossDead alive

isPlayerAlive :: State -> Bool
isPlayerAlive ((hp, _, _, _), _, _) = hp > 0

isBossDead :: State -> Bool
isBossDead (_, (hp, _, _), _) = hp <= 0

manaSpent :: State -> Int
manaSpent (_, _, x) = x

startPlayerTurn :: State -> State
startPlayerTurn (player, boss, spent) = ((php - 1, pma, psh, pre), boss, spent)
  where
    (php, pma, psh, pre) = player

startTurn :: State -> State
startTurn (player, boss, spent) =
  ( ( php, -- player hit points
      t pma (pma + 101) (pre > 0), -- player mana
      t 0 (psh - 1) (psh > 0), -- player shield
      t pre (pre - 1) (pre > 0) -- player recharge
    ),
    ( t bhp (bhp - 3) (bpo > 0), -- boss hit points
      bda, -- boss attack
      t 0 (bpo - 1) (bpo > 0) -- boss poison
    ),
    spent
  )
  where
    (bhp, bda, bpo) = boss
    (php, pma, psh, pre) = player

castMissile :: State -> State
castMissile (player, boss, spent)
  | pma < 53 = ((0, 0, 0, 0), boss, spent)
  | otherwise = ((php, pma - 53, psh, pre), (bhp - 4, bda, bpo), spent + 53)
  where
    (bhp, bda, bpo) = boss
    (php, pma, psh, pre) = player

castDrain (player, boss, spent)
  | pma < 73 = ((0, 0, 0, 0), boss, spent)
  | otherwise = ((php + 2, pma - 73, psh, pre), (bhp - 2, bda, bpo), spent + 73)
  where
    (bhp, bda, bpo) = boss
    (php, pma, psh, pre) = player

castShield (player, boss, spent)
  | pma < 113 = ((0, 0, 0, 0), boss, spent)
  | psh > 1 = ((0, 0, 0, 0), boss, spent)
  | otherwise = ((php, pma - 113, psh + 6, pre), boss, spent + 113)
  where
    (php, pma, psh, pre) = player

castPoison (player, boss, spent)
  | pma < 173 = ((0, 0, 0, 0), boss, spent)
  | bpo > 1 = ((0, 0, 0, 0), boss, spent)
  | otherwise = ((php, pma - 173, psh, pre), (bhp, bda, bpo + 6), spent + 173)
  where
    (bhp, bda, bpo) = boss
    (php, pma, psh, pre) = player

castRecharge (player, boss, spent)
  | pma < 229 = ((0, 0, 0, 0), boss, spent)
  | pre > 1 = ((0, 0, 0, 0), boss, spent)
  | otherwise = ((php, pma - 229, psh, pre + 5), boss, spent + 229)
  where
    (php, pma, psh, pre) = player

hit :: State -> State
hit (player, boss, spent)
  | bhp <= 0 = (player, (0, 0, 0), spent)
  | otherwise = ((php - max 1 (bda - t 0 7 (psh > 0)), pma, psh, pre), boss, spent)
  where
    (bhp, bda, _) = boss
    (php, pma, psh, pre) = player

parse :: String -> Boss
parse xs = (read hp, read damage, 0)
  where
    [line1, line2] = lines xs
    [_, _, hp] = words line1
    [_, damage] = words line2

t :: a -> a -> Bool -> a
t a _ False = a
t _ a True = a

main :: IO ()
main = readFile "day22.dat" >>= print . solution
