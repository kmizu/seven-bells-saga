module Main (main) where

import qualified Battle
import qualified BattleSpec
import Control.Monad (unless)
import Data.List (foldl')
import Journey
import MapData (MapId(..), tileSize)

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

walkToTile :: String -> Int -> Int -> World -> IO World
walkToTile name targetTX targetTY w0 = go (600 :: Int) w0
  where
    startPl = place (route w0)
    (gx, gy) = tileCenter targetTX targetTY
    go 0 w = fail ("walkToTile stalled at " ++ name ++ " " ++ show (route w))
    go fuel w = case phase w of
      Walk | place (route w) /= startPl -> pure w
           | otherwise ->
        let r = route w
            dx = gx - px r
            dy = gy - py r
        in if abs dx <= 8 && abs dy <= 8
             then pure w
             else
               let kx = if dx > 6 then 8 else if dx < -6 then 4 else 0
                   ky = if dy > 6 then 2 else if dy < -6 then 1 else 0
               in go (fuel - 1) (step (kx + ky + 256) 0 w)
      _ -> pure w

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

  -- 1. Start in AshbellTown (2D Top-Down Town!) & watch Tales-style Skit 0
  start <- clearTalkAndChapter (press 16 (initial Nothing))
  assert "starts in MapAshbell with Ren, Mizuki, Celes"
    (place (route start) == MapAshbell && party (route start) == [Battle.Ren, Battle.Mizuki, Battle.Celes])
  let skitOpen = press 1024 start
  afterSkit <- await "finish skit" (\w -> phase w == Walk) (press 16) skitOpen
  assert "Skit 0 watched" (0 `elem` seenSkits (route afterSkit))

  -- 2. Walk East along Main Ave (y=9) then South to Lize (20, 15) in 2D town!
  t1 <- walkToTile "ashbell east ave" 20 9 afterSkit
  meetLize <- walkToTile "walk south to Lize" 20 15 t1
  withLize <- clearTalkAndChapter meetLize
  assert "Lize recruited in 2D AshbellTown (4 heroes)" (length (party (route withLize)) == 4)

  -- 3. Walk to South Gate (15, 21) to step out into the 2D Open Overworld Grasslands!
  t2 <- walkToTile "ashbell center ave" 15 15 withLize
  outWorld <- walkToTile "ashbell south gate" 15 21 t2 >>= clearTalkAndChapter
  assert "walked out South Gate into 2D MapOverworld!" (place (route outWorld) == MapOverworld)
  assert "landed in SW grasslands outside Ashbell" (px (route outWorld) `div` tileSize == 10)

  -- 4. Visit MistriaTown (World Map 1) -> walk North up main street to Kain (15, 8) -> exit South Gate to Overworld -> fight Boss 1 at (33, 6)
  inMistria <- travelWorldMap 1 outWorld
  meetKain <- walkToTile "mistria plaza Kain" 15 8 inMistria
  withKain <- clearTalkAndChapter meetKain
  assert "Kain recruited (5 heroes)" (length (party (route withKain)) == 5)
  outMistria <- walkToTile "mistria south gate" 15 21 withKain >>= clearTalkAndChapter
  assert "exited Mistria into Northern Overworld" (place (route outMistria) == MapOverworld)
  -- Walk along North Highway (y=9) -> East to (33, 9) -> North to Boss 1 (33, 6)
  let walkPastMobs tx ty w0 = do
        w1 <- walkToTile "overworld step" tx ty w0
        case phase w1 of
          Fight _ _ -> winFight w1 >>= clearTalkAndChapter >>= walkPastMobs tx ty
          _         -> pure w1
  b1Approach <- walkPastMobs 33 9 outMistria
  b1Hit <- walkToTile "boss 1 monument" 33 6 b1Approach
  afterB1 <- clearTalkAndChapter b1Hit >>= winFight >>= clearTalkAndChapter
  assert "Bell 1 stopped on Overworld" (1 `elem` bells (route afterB1))

  -- 5. Visit GalvaTown (World Map 2) -> recruit Gald (15, 9) & Vargas (23, 17) -> exit -> fight Boss 2 at (50, 12)
  inGalva <- travelWorldMap 2 afterB1
  withGald <- walkToTile "galva Gald" 15 9 inGalva >>= clearTalkAndChapter
  tV1 <- walkToTile "galva south ave" 15 17 withGald
  withVargas <- walkToTile "galva dock Vargas" 23 17 tV1 >>= clearTalkAndChapter
  assert "Gald & Vargas recruited (7 heroes)" (length (party (route withVargas)) == 7)
  tGExit <- walkToTile "galva center" 15 17 withVargas
  outGalva <- walkToTile "galva south gate" 15 21 tGExit >>= clearTalkAndChapter
  b2Step <- walkPastMobs 50 21 outGalva
  b2Hit <- walkToTile "boss 2 monument" 50 12 b2Step
  afterB2 <- clearTalkAndChapter b2Hit >>= winFight >>= clearTalkAndChapter
  assert "Bell 2 stopped on Overworld" (2 `elem` bells (route afterB2))

  -- 6. Visit SolarisTown (World Map 3) -> recruit Fiona (11, 18) (8th hero!) -> swap Fiona into Active 4 -> exit -> fight Boss 3 at (44, 34)
  inSolaris <- travelWorldMap 3 afterB2
  withFiona <- walkToTile "solaris Fiona" 11 18 inSolaris >>= clearTalkAndChapter
  assert "All 8 heroes recruited!" (length (party (route withFiona)) == 8)
  let mn0 = press 8 (press 128 withFiona)
      mn1 = press 16 (iterate (press 2) mn0 !! 3)
      mn2 = press 16 (iterate (press 2) mn1 !! 4)
      swapped = press 128 mn2
  assert "Fiona swapped into active 4" (Battle.Fiona `elem` take 4 (party (route swapped)))
  outSolaris <- walkToTile "solaris south gate" 15 21 swapped >>= clearTalkAndChapter
  b3Hit <- walkPastMobs 44 34 outSolaris
  afterB3 <- clearTalkAndChapter b3Hit >>= winFight >>= clearTalkAndChapter
  assert "All 3 bells stopped -> Celestial Bridge unlocked!" (sanctumOpen (route afterB3))

  -- 7. Travel to Sanctum Bridge (World Map 4) -> walk East across Celestial Bridge onto Central Island (29, 20) -> Final Boss -> Credits!
  atBridge <- travelWorldMap 4 afterB3
  finalHit <- walkToTile "cross bridge to final boss" 29 20 atBridge
  ending <- clearTalkAndChapter finalHit >>= winFight >>= clearTalkAndChapter
  assert "Full 2D Top-Down 8-Hero JRPG reaches Credits" (case phase ending of Credits -> True; _ -> False)
  putStrLn "Journey OK: 4-direction 2D towns, seamless Overworld grasslands/forest/desert, 8 heroes, party swap, Skits, Celestial Bridge & Credits"
