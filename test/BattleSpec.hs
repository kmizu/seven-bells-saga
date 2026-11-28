module BattleSpec (check) where

import Battle
import Control.Monad (unless)

check :: IO ()
check = do
  let encMob   = Encounter 13 "テスト交戦" False [0, 1] 60
      encBoss  = Encounter 20 "深淵の七鐘聖域" True [5, 2, 5] 500
      party2   = [Nagi, Akari]
      party5   = [Nagi, Akari, Suzu, Genji, Leila]

  -- 1. Cancel from target select returns to RS3 command window; cancel from hero 1 returns to hero 0
  let opening = newBattle encMob party2 FerryLine [] 0 0
      backTgt = input [16, 32] opening
  assert "cancel from target returns to RS3 command window" (tickBattle 0 backTgt == opening)
  let backH   = input [16, 16, 32] opening
  assert "cancel from second hero returns to first hero" (tickBattle 0 backH == opening)

  -- 2. Weapon 0 -> Row 1 sparks BellCrush & Dawn
  let sparked = runTurn [(0, 1), (0, 1)] opening
  assert "Nagi sparked BellCrush from Club" (BellCrush `elem` learnedMoves sparked)
  assert "Akari sparked Dawn from Blade" (Dawn `elem` learnedMoves sparked)

  -- 3. Left/Right (key 8) switches weapon! Secondary weapons spark HighNabla & FinalLetter
  let secondary = runTurn [(1, 1), (1, 1)] opening
  assert "Nagi sparked HighNabla from Axe" (HighNabla `elem` learnedMoves secondary)
  assert "Akari sparked FinalLetter from Dagger" (FinalLetter `elem` learnedMoves secondary)

  -- 4. Leila's Bow (ShadowBind -> PhoenixArrow) & Sun Magic (SolarWind -> SunBless) in 5-hero party!
  let leilaTest = newBattle encMob [Leila, Akari] AzureDragon [] 0 1
      leilaBow  = runTurn [(0, 1), (0, 1)] leilaTest
  assert "Leila sparked PhoenixArrow from Bow" (PhoenixArrow `elem` learnedMoves leilaBow)
  let leilaSun  = runTurn [(1, 1), (0, 0)] leilaTest
  assert "Leila sparked SunBless from Sun Magic" (SunBless `elem` learnedMoves leilaSun)

  -- 5. Full 5-hero party with AzureDragon formation defeats Final Boss & sparks >= 4 techs!
  let bossInit = newBattle encBoss party5 AzureDragon [] 45 0
      bossEnd  = playToWin 5 bossInit
  assert "5-hero party defeats final boss + 2 wisps" (outcome bossEnd == 1)
  assert "5-hero party learned multiple Hirameki techs" (length (learnedMoves bossEnd) >= 4)

  -- 6. Guard-only battle ends in defeat
  let guardOnly = iterate (runTurn [(2, 0), (2, 2)]) (newBattle encBoss party2 FerryLine [] 0 0) !! 80
  assert "guard-only battle ends in defeat" (outcome guardOnly == 2)

  putStrLn "Battle OK: 5-hero party, Leila Bow/Sun Hirameki, AzureDragon, weapon tiers, RS3 menu, final boss clear"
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
