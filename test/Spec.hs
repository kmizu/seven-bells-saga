module Main (main) where

import qualified Battle
import qualified BattleSpec
import Control.Monad (unless)
import Data.List (foldl')
import Journey

assert :: String -> Bool -> IO ()
assert message valid = unless valid (fail message)

press :: Int -> World -> World
press = step 0

await :: String -> (World -> Bool) -> (World -> World) -> World -> IO World
await name done next = go (900 :: Int)
  where
    go fuel w | done w = pure w
              | fuel == 0 = fail ("stalled at " ++ name ++ " " ++ show (route w))
              | otherwise = go (fuel - 1) (next w)

clearTalkAndChapter :: World -> IO World
clearTalkAndChapter = await "talk/chapter" inWalkOrFight (press 16)
  where
    inWalkOrFight w = case phase w of
      Walk      -> True
      Fight _ _ -> True
      Credits   -> True
      _         -> False

walkTo :: String -> Int -> (Route -> Bool) -> World -> IO World
walkTo name keys arrived w = await name stop (step keys 0) w
  where
    stop v = case phase v of
      Walk -> arrived (route v)
      _    -> True

winFight :: World -> IO World
winFight = go (1 :: Int)
  where
    go n w = case phase w of
      Fight _ _ | n <= 40 ->
        let k = min 4 (length (party (route w)))
            stepH st =
              let s1 = if n `mod` 3 == 2 then press 16 (press 2 st) else press 16 st
              in case phase s1 of
                   Fight _ b | Battle.isTargeting b -> press 16 s1
                   _ -> s1
            afterCmds = iterate stepH w !! k
            w' = foldl' (flip press) afterCmds (replicate 560 0)
        in go (n + 1) w'
      Fight _ _ -> fail "battle did not end"
      Fallen _ -> fail "winning strategy lost"
      _ -> pure w

travelWorldMap :: Int -> World -> IO World
travelWorldMap targetIdx w = do
  let m0 = press 512 w
      cur = case phase m0 of WorldMap i -> i; _ -> 0
      steps = (targetIdx - cur) `mod` length worldNodes
      m1 = iterate (press 8) m0 !! steps
      m2 = press 16 m1
  clearTalkAndChapter m2

main :: IO ()
main = do
  BattleSpec.check

  -- 1. Start in AshbellTown with Ren, Mizuki, Celes -> watch Tales-style Skit 0 (T key = 1024)!
  start <- clearTalkAndChapter (press 16 (initial Nothing))
  assert "starts with Ren, Mizuki, Celes" (party (route start) == [Battle.Ren, Battle.Mizuki, Battle.Celes])
  let skitOpen = press 1024 start
  assert "T key opens Tales-style Skit 0" (case phase skitOpen of Skit 0 0 -> True; _ -> False)
  afterSkit <- await "finish skit" (\w -> phase w == Walk) (press 16) skitOpen
  assert "Skit 0 recorded in seenSkits" (0 `elem` seenSkits (route afterSkit))

  -- 2. Recruit Lize in AshbellTown (4th hero)
  meetLize <- await "meet Lize" (\w -> case phase w of Talk (RecruitHero Battle.Lize) _ -> True; _ -> False) (step (8 + 256) 0) afterSkit
  withLize <- clearTalkAndChapter meetLize
  assert "Lize joined (4 heroes)" (length (party (route withLize)) == 4)

  -- 3. MistriaPier -> recruit Kain (5th hero!) -> defeat Bell Boss 1
  inMistria <- travelWorldMap 1 withLize
  meetKain <- await "meet Kain" (\w -> case phase w of Talk (RecruitHero Battle.Kain) _ -> True; _ -> False) (step (8 + 256) 0) inMistria
  withKain <- clearTalkAndChapter meetKain
  assert "Kain joined (5 heroes)" (length (party (route withKain)) == 5)
  inHighland <- await "enter Highland" (\w -> place (route w) == MistriaHighland) (step (8 + 256) 0) withKain >>= clearTalkAndChapter
  northH <- walkTo "highland north" 1 ((<= 292) . py) inHighland
  eastH  <- walkTo "highland east" (8 + 256) ((>= 1440) . px) northH
  lineH  <- walkTo "boss 1 line" 2 ((>= 362) . py) eastH
  b1Talk <- await "boss 1" (\w -> case phase w of Talk (BeforeBoss 1) _ -> True; _ -> False) (step 8 0) lineH
  afterB1 <- clearTalkAndChapter b1Talk >>= winFight >>= clearTalkAndChapter
  assert "Bell 1 stopped" (1 `elem` bells (route afterB1))

  -- 4. GalvaMarket -> Blacksmith upgrade -> recruit Gald (6th) & Vargas (7th) -> defeat Bell Boss 2
  inGalva <- travelWorldMap 2 afterB1
  atSmith <- walkTo "to smith" 8 ((>= 420) . px) inGalva
  let shopBought = press 32 (press 16 (press 16 atSmith))
  assert "Blacksmith upgraded to +1" (weaponTier (route shopBought) == 1)
  meetGald <- await "meet Gald" (\w -> case phase w of Talk (RecruitHero Battle.Gald) _ -> True; _ -> False) (step (8 + 256) 0) shopBought
  withGald <- clearTalkAndChapter meetGald
  meetVargas <- await "meet Vargas" (\w -> case phase w of Talk (RecruitHero Battle.Vargas) _ -> True; _ -> False) (step (8 + 256) 0) withGald
  withVargas <- clearTalkAndChapter meetVargas
  assert "Gald & Vargas joined (7 heroes)" (length (party (route withVargas)) == 7)
  inGate <- await "enter GalvaGate" (\w -> place (route w) == GalvaGate) (step (8 + 256) 0) withVargas >>= clearTalkAndChapter
  northG <- walkTo "gate north" 1 ((<= 292) . py) inGate
  eastG  <- walkTo "gate east" (8 + 256) ((>= 1440) . px) northG
  lineG  <- walkTo "boss 2 line" 2 ((>= 362) . py) eastG
  b2Talk <- await "boss 2" (\w -> case phase w of Talk (BeforeBoss 2) _ -> True; _ -> False) (step 8 0) lineG
  afterB2 <- clearTalkAndChapter b2Talk >>= winFight >>= clearTalkAndChapter
  assert "Bell 2 stopped" (2 `elem` bells (route afterB2))

  -- 5. SolarisCity -> recruit Fiona (8th hero! Full 8-hero roster!) -> swap Fiona into Active 4 via Menu -> defeat Bell Boss 3
  inSolaris <- travelWorldMap 3 afterB2
  meetFiona <- await "meet Fiona" (\w -> case phase w of Talk (RecruitHero Battle.Fiona) _ -> True; _ -> False) (step (8 + 256) 0) inSolaris
  withFiona <- clearTalkAndChapter meetFiona
  assert "All 8 heroes recruited!" (length (party (route withFiona)) == 8)

  -- Test Party Swap Menu: open Menu (128), switch to Party tab (8), pick slot 3 (Lize), swap with slot 7 (Fiona)!
  let mn0 = press 8 (press 128 withFiona)
      mn1 = press 16 (iterate (press 2) mn0 !! 3)
      mn2 = press 16 (iterate (press 2) mn1 !! 4)
      swapped = press 128 mn2
  assert "Fiona swapped into active 4 battle party" (Battle.Fiona `elem` take 4 (party (route swapped)))

  inCloister <- await "enter Cloister" (\w -> place (route w) == SolarisCloister) (step (8 + 256) 0) swapped >>= clearTalkAndChapter
  northC <- walkTo "cloister north" 1 ((<= 292) . py) inCloister
  eastC  <- walkTo "cloister east" (8 + 256) ((>= 1440) . px) northC
  lineC  <- walkTo "boss 3 line" 2 ((>= 362) . py) eastC
  b3Talk <- await "boss 3" (\w -> case phase w of Talk (BeforeBoss 3) _ -> True; _ -> False) (step 8 0) lineC
  afterB3 <- clearTalkAndChapter b3Talk >>= winFight >>= clearTalkAndChapter
  assert "All 3 bells stopped -> AbyssalSanctum unlocked" (sanctumOpen (route afterB3))

  -- 6. Final Boss in AbyssalSanctum -> Romantic Epilogue -> Credits!
  inSanctum <- travelWorldMap 4 afterB3
  northS <- walkTo "sanctum north" 1 ((<= 292) . py) inSanctum
  eastS  <- walkTo "sanctum east" (8 + 256) ((>= 1400) . px) northS
  lineS  <- walkTo "final boss line" 2 ((>= 362) . py) eastS
  finalTalk <- await "final boss" (\w -> case phase w of Talk (BeforeBoss 9) _ -> True; _ -> False) (step 8 0) lineS
  ending <- clearTalkAndChapter finalTalk >>= winFight >>= clearTalkAndChapter
  assert "Full 8-hero JRPG campaign reaches Credits" (case phase ending of Credits -> True; _ -> False)
  putStrLn "Journey OK: 8 heroes, Active/Reserve party swap, Tales-style Skits, 4 nations, World Map, Blacksmith & Credits"
