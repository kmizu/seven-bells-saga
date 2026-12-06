module BattleSpec (check) where

import Battle
import Control.Monad (unless)

check :: IO ()
check = do
  let encMob   = Encounter 13 "テスト交戦" False [0, 1] 60
      encBoss  = Encounter 20 "深淵の七鐘聖域" True [5, 2, 5] 500
      party2   = [Ren, Mizuki]
      party4A  = [Ren, Mizuki, Celes, Lize]
      party4B  = [Kain, Fiona, Gald, Vargas]

  -- 1. Cancel from target select returns to RS3 command window; cancel from hero 1 returns to hero 0
  let opening = newBattle encMob party2 FerryLine [] 0 0
      backTgt = input [16, 32] opening
  assert "cancel from target returns to RS3 command window" (tickBattle 0 backTgt == opening)
  let backH   = input [16, 16, 32] opening
  assert "cancel from second hero returns to first hero" (tickBattle 0 backH == opening)

  -- 2. Ren Blade (Surge -> Dawn) & Mizuki Water (Tide -> Maelstrom) spark!
  let sparked = runTurn [(0, 1), (0, 1)] opening
  assert "Ren sparked Dawn" (Dawn `elem` learnedMoves sparked)
  assert "Mizuki sparked Maelstrom" (Maelstrom `elem` learnedMoves sparked)

  -- 3. Celes Bow (ShadowBind -> PhoenixArrow) & Lize Club (Break -> BellCrush)
  let pair2 = newBattle encMob [Celes, Lize] AzureDragon [] 0 0
      sp2   = runTurn [(0, 1), (0, 1)] pair2
  assert "Celes sparked PhoenixArrow" (PhoenixArrow `elem` learnedMoves sp2)
  assert "Lize sparked BellCrush" (BellCrush `elem` learnedMoves sp2)

  -- 4. Alternate 4-hero party (Kain, Fiona, Gald, Vargas) defeats Final Boss!
  let bossA = playToWin 4 (newBattle encBoss party4A AzureDragon [] 45 1)
      bossB = playToWin 4 (newBattle encBoss party4B ReverseSpear [] 45 1)
  assert "Core 4-hero party defeats final boss" (outcome bossA == 1)
  assert "Swapped 4-hero party (Kain/Fiona/Gald/Vargas) defeats final boss" (outcome bossB == 1)
  assert "Swapped party sparked multiple Hirameki techs" (length (learnedMoves bossB) >= 3)

  -- 5. Guard-only battle ends in defeat
  let guardOnly = iterate (runTurn [(2, 2), (1, 0)]) (newBattle encBoss party2 FerryLine [] 0 0) !! 80
  assert "guard-only battle ends in defeat" (outcome guardOnly == 2)

  putStrLn "Battle OK: 8-hero roster, 4-active RS3 menu, multi-weapon Hirameki, swapped-party boss clear, defeat"
  where
    assert msg yes = unless yes (fail msg)

input :: [Int] -> Battle -> Battle
input keys b = foldl (flip tickBattle) b keys

runTurn :: [(Int, Int)] -> Battle -> Battle
runTurn cmds b =
  let stepHero st (wRight, rDown) =
        let s1 = input (replicate wRight 8 ++ replicate rDown 2 ++ [16]) st
        in if isTargeting s1 then input [16] s1 else s1
      afterCmds = foldl stepHero b cmds
  in input (replicate 560 0) afterCmds

playToWin :: Int -> Battle -> Battle
playToWin partySize = go (1 :: Int)
  where
    go t b
      | t > 35 || outcome b /= 0 = b
      | t `mod` 3 == 2 = go (t + 1) (runTurn (replicate partySize (0, 1)) b)
      | otherwise      = go (t + 1) (runTurn (replicate partySize (0, 0)) b)
