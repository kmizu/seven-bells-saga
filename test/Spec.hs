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
        let k = length (party (route w))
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
  let m0 = press 512 w -- open WorldMap via Q
      cur = case phase m0 of WorldMap i -> i; _ -> 0
      steps = (targetIdx - cur) `mod` length worldNodes
      m1 = iterate (press 8) m0 !! steps
      m2 = press 16 m1
  clearTalkAndChapter m2

main :: IO ()
main = do
  BattleSpec.check

  -- 1. Start in Ashbell Free City (Town!)
  start <- clearTalkAndChapter (press 16 (initial Nothing))
  assert "starts in AshbellTown with Nagi & Akari"
    (place (route start) == AshbellTown && party (route start) == [Battle.Nagi, Battle.Akari])

  -- 2. Open Formation Menu (C/Tab), switch to AzureDragon (index 3)
  let m1 = press 128 start
      m2 = press 16 (iterate (press 2) m1 !! 3)
      m3 = press 128 m2
  assert "menu sets AzureDragon formation" (formation (route m3) == Battle.AzureDragon)

  -- 3. Travel via World Map to MistriaPier (index 1) -> recruit Suzu -> defeat Bell Boss 1!
  inMistria <- travelWorldMap 1 m3
  assert "WorldMap travel to MistriaPier" (place (route inMistria) == MistriaPier)
  meetSuzu <- await "meet Suzu" (\w -> case phase w of Talk SuzuJoin _ -> True; _ -> False) (step (8 + 256) 0) inMistria
  withSuzu <- clearTalkAndChapter meetSuzu
  assert "Suzu joined (3 heroes)" (length (party (route withSuzu)) == 3)
  inHighland <- await "enter Highland" (\w -> place (route w) == MistriaHighland) (step (8 + 256) 0) withSuzu >>= clearTalkAndChapter
  northH <- walkTo "highland north" 1 ((<= 292) . py) inHighland
  eastH  <- walkTo "highland east" (8 + 256) ((>= 1440) . px) northH
  lineH  <- walkTo "boss 1 line" 2 ((>= 362) . py) eastH
  b1Talk <- await "boss 1" (\w -> case phase w of Talk (BeforeBoss 1) _ -> True; _ -> False) (step 8 0) lineH
  afterB1 <- clearTalkAndChapter b1Talk >>= winFight >>= clearTalkAndChapter
  assert "Bell 1 rung & Crowns earned" (1 `elem` bells (route afterB1) && crowns (route afterB1) >= 200)

  -- 4. Travel via World Map to GalvaMarket (index 2) -> upgrade weapons at Blacksmith -> recruit Genji -> defeat Bell Boss 2!
  inGalva <- travelWorldMap 2 afterB1
  -- Upgrade weapons at Galva Blacksmith (x=440)
  atSmith <- walkTo "to smith" 8 ((>= 420) . px) inGalva
  let shopOpen = press 16 atSmith
      shopBought = press 32 (press 16 shopOpen)
  assert "Blacksmith upgraded weapons to +1" (weaponTier (route shopBought) == 1)
  meetGenji <- await "meet Genji" (\w -> case phase w of Talk GenjiJoin _ -> True; _ -> False) (step (8 + 256) 0) shopBought
  withGenji <- clearTalkAndChapter meetGenji
  assert "Genji joined (4 heroes)" (length (party (route withGenji)) == 4)
  inGate <- await "enter GalvaGate" (\w -> place (route w) == GalvaGate) (step (8 + 256) 0) withGenji >>= clearTalkAndChapter
  northG <- walkTo "gate north" 1 ((<= 292) . py) inGate
  eastG  <- walkTo "gate east" (8 + 256) ((>= 1440) . px) northG
  lineG  <- walkTo "boss 2 line" 2 ((>= 362) . py) eastG
  b2Talk <- await "boss 2" (\w -> case phase w of Talk (BeforeBoss 2) _ -> True; _ -> False) (step 8 0) lineG
  afterB2 <- clearTalkAndChapter b2Talk >>= winFight >>= clearTalkAndChapter
  assert "Bell 2 rung" (2 `elem` bells (route afterB2))

  -- 5. Travel via World Map to SolarisCity (index 3) -> recruit Leila (5th hero!) -> defeat Bell Boss 3 -> Sanctum Unlocks!
  inSolaris <- travelWorldMap 3 afterB2
  meetLeila <- await "meet Leila" (\w -> case phase w of Talk LeilaJoin _ -> True; _ -> False) (step (8 + 256) 0) inSolaris
  withLeila <- clearTalkAndChapter meetLeila
  assert "Full 5-hero party assembled (with Leila)" (length (party (route withLeila)) == 5)
  inCloister <- await "enter Cloister" (\w -> place (route w) == SolarisCloister) (step (8 + 256) 0) withLeila >>= clearTalkAndChapter
  northC <- walkTo "cloister north" 1 ((<= 292) . py) inCloister
  eastC  <- walkTo "cloister east" (8 + 256) ((>= 1440) . px) northC
  lineC  <- walkTo "boss 3 line" 2 ((>= 362) . py) eastC
  b3Talk <- await "boss 3" (\w -> case phase w of Talk (BeforeBoss 3) _ -> True; _ -> False) (step 8 0) lineC
  afterB3 <- clearTalkAndChapter b3Talk >>= winFight >>= clearTalkAndChapter
  assert "All 3 regional bells rung -> AbyssalSanctum unlocked!" (sanctumOpen (route afterB3))

  -- 6. Travel via World Map to AbyssalSanctum (index 4) -> Final 5-Hero Boss -> Epilogue -> Credits!
  inSanctum <- travelWorldMap 4 afterB3
  assert "entered AbyssalSanctum" (place (route inSanctum) == AbyssalSanctum)
  northS <- walkTo "sanctum north" 1 ((<= 292) . py) inSanctum
  eastS  <- walkTo "sanctum east" (8 + 256) ((>= 1400) . px) northS
  lineS  <- walkTo "final boss line" 2 ((>= 362) . py) eastS
  finalTalk <- await "final boss" (\w -> case phase w of Talk (BeforeBoss 9) _ -> True; _ -> False) (step 8 0) lineS
  ending <- clearTalkAndChapter finalTalk >>= winFight >>= clearTalkAndChapter
  assert "Full continental campaign reaches Credits" (case phase ending of Credits -> True; _ -> False)
  putStrLn "Journey OK: 4 nations, World Map, Blacksmith/Inn towns, 5-hero party, 3 regional bells, Abyssal Sanctum & Credits"
