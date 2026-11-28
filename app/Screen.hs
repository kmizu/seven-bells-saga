module Screen (render) where

import Battle
  ( Formation(..), HeroId(..), Move(..), formationDesc, formationName, heroActorId
  , heroName, moveName, renderBattle
  )
import Control.Monad (forM_, when)
import Data.List (sortOn)
import Draw
import Journey

ink, deep, gold, paper, soft, sea, vermilion, cyan :: Int
ink       = 0x121f2b
deep      = 0x233746
gold      = 0xf4c06c
paper     = 0xffefd5
soft      = 0xb6cacc
sea       = 0x81d8c3
vermilion = 0xbf513e
cyan      = 0x7ce6f0

render :: World -> IO ()
render w = case phase w of
  Title             -> renderTitle w
  Chapter loc timer -> renderChapter loc timer t
  WorldMap sel      -> renderWorldMap w sel
  Walk              -> renderWalk w
  Shop sel          -> renderWalk w >> renderShop w sel
  Menu sel          -> renderWalk w >> renderMenu w sel
  Talk story n      -> renderTalk w story n
  Fight _ b         -> renderBattle b t
  Fallen _          -> renderFallen t
  Credits           -> renderCredits w
  where t = clock w

renderTitle :: World -> IO ()
renderTitle w = do
  let t = clock w
  backdrop 0 t
  foreground 0 t 480 340
  boxAlpha 42 82 470 236 ink 195
  box 42 82 4 236 gold
  label 68 96 15 gold "S E V E N   B E L L S   S A G A"
  label 66 126 68 ink "蒼鐘戦記"
  label 64 123 68 paper "蒼鐘戦記"
  box 68 212 310 2 gold
  label 68 228 19 paper "四つの国と七つの鐘――五人の英雄が海を渡る。"
  label 68 260 15 soft "長編ロマサガ風フリーシナリオRPG（最大5人パーティ）"
  label 68 286 14 sea  "世界地図(Q)・街の鍛冶屋＆宿屋・武器別閃きバトル"
  let option y ix txt = do
        box 68 y 230 39 (if titleChoice w == ix then gold else ink)
        label 86 (y + 5) 21 (if titleChoice w == ix then ink else soft) txt
  option 344 0 "はじめから"
  when (checkpoint w /= Nothing) (option 390 1 "つづきから")
  footer "↑ ↓ 選択     Z / Enter 決定     Q 世界地図     C / Tab 陣形・記録" w

renderChapter :: Place -> Int -> Int -> IO ()
renderChapter loc timer t = do
  let (nation, name, sub, sc) = placeInfo loc
  backdrop sc t
  boxAlpha 0 0 960 540 0x0a131c 195
  box 160 198 640 2 gold
  box 160 338 640 2 gold
  label 180 214 19 gold (nation ++ "   ／   S E V E N   B E L L S   S A G A")
  label 180 246 44 paper name
  label 180 302 20 soft sub
  when (timer > 18) $
    label 650 356 15 gold "Z / Enter  スキップ"

-- Interactive Azure Ring Continent World Map (Romancing SaGa style!)
renderWorldMap :: World -> Int -> IO ()
renderWorldMap w sel = do
  let r = route w
      t = clock w
      cur = worldNodes !! (sel `mod` length worldNodes)
  backdrop 11 t
  -- Top Banner
  boxAlpha 0 0 960 54 0x0c1926 215
  box 0 53 960 2 gold
  label 24 12 22 gold "蒼環大陸  ／  WORLD MAP"
  label 340 16 16 paper ("解放した蒼鐘： " ++ show (length (bells r)) ++ " / 3     仲間： " ++ show (length (party r)) ++ " / 5     " ++ show (crowns r) ++ " C")
  -- Plot all 5 continental nodes directly on the painted world map!
  forM_ (zip [0..] worldNodes) $ \(i, n) -> do
    let isSel = i == (sel `mod` length worldNodes)
        locked = mnNeed3 n && not (sanctumOpen r)
        cleared = case mnPlace n of
          MistriaPier -> 1 `elem` bells r
          GalvaMarket -> 2 `elem` bells r
          SolarisCity -> 3 `elem` bells r
          _           -> False
        x = mnX n; y = mnY n
        pulse = if isSel then (t `div` 5) `mod` 4 else 0
        dotCol | locked  = 0x607080
               | isSel   = gold
               | cleared = sea
               | otherwise = paper
    -- Outer ring & beacon pin
    box (x - 10 - pulse) (y - 10 - pulse) (20 + pulse * 2) (20 + pulse * 2) (if isSel then vermilion else ink)
    box (x - 7) (y - 7) 14 14 dotCol
    -- Compact floating city nameplate
    boxAlpha (x - 68) (y + 14) 136 22 0x0c1a28 215
    box (x - 68) (y + 14) 136 1 (if isSel then gold else deep)
    label (x - 62) (y + 17) 12 (if locked then soft else if isSel then gold else paper)
      (mnNation n ++ if cleared then " ★" else if locked then " [封印]" else "")
    when isSel $ do
      let bob = (t `div` 6) `mod` 4
      label (x - 10) (y - 34 - bob) 20 gold "▼"
  -- Bottom Selected Destination Card
  boxAlpha 24 446 912 80 0x0c1a28 230
  box 24 446 912 2 gold
  label 42 456 20 gold (mnNation cur ++ "  —  " ++ mnTitle cur)
  let lockedCur = mnNeed3 cur && not (sanctumOpen r)
  label 42 486 16 (if lockedCur then vermilion else paper)
    (if lockedCur then "【封印中】北・東・南の三国にある『蒼鐘』をすべて解放すると渡航できます！" else mnDesc cur)
  label 646 490 14 cyan "←→↑↓ 行先選択   Z 渡航   X/Q 戻る"

renderWalk :: World -> IO ()
renderWalk w = do
  let r = route w
      loc = place r
      t = clock w
      (nation, areaName, _, sc) = placeInfo loc
      camX = max 0 (min (worldWidth - 960) (px r - 480))
  backdropAt sc t camX (py r)
  renderFieldWorld w camX sc
  foreground sc t camX (py r)
  -- Top-Left Location Card
  boxAlpha 16 14 256 54 ink 225
  box 16 14 4 54 gold
  label 32 18 13 gold (nation ++ (if isTown loc then "  [街]" else "  [街道・遺跡]"))
  label 32 36 21 paper areaName
  -- Top-Center Objective & Crowns
  boxAlpha 284 14 392 42 ink 220
  label 296 18 14 gold ("目的：" ++ take 24 (objectiveText r))
  label 296 36 13 sea ("所持金 " ++ show (crowns r) ++ "C   武具 +" ++ show (weaponTier r) ++ "   蒼鐘 " ++ show (length (bells r)) ++ "/3")
  renderMiniMap r
  let prompt
        | Just npc <- nearNpc r = "Z / Enter   " ++ npcName npc
        | nearLamp r            = "Z / Enter   導灯に火を移す（＋30C）"
        | nearRelic r           = "Z / Enter   古の守り鐘を調べる（全員HP＋15）"
        | otherwise             = "矢印/WASD 移動   Shift ダッシュ   Q 世界地図   C/Tab 陣形・記録"
  footer prompt w

renderMiniMap :: Route -> IO ()
renderMiniMap r = do
  let mx = 688; my = 14; mw = 256; mh = 42
      toMap x = mx + 12 + (x * (mw - 24)) `div` worldWidth
  boxAlpha mx my mw mh ink 225
  box mx my mw 1 deep
  label (mx + 10) (my + 4) 11 soft "AREA MAP (1800m)"
  box (mx + 12) (my + 26) (mw - 24) 3 deep
  case lampPosition (place r) of
    Just (lx, _) -> box (toMap lx - 3) (my + 22) 6 10 (if place r `elem` lights r then gold else soft)
    Nothing -> pure ()
  case relicPosition (place r) of
    Just (rx, _) | place r `notElem` relics r -> box (toMap rx - 2) (my + 23) 5 8 cyan
    _ -> pure ()
  forM_ (fieldNpcs r) $ \n ->
    box (toMap (npcX n) - 2) (my + 22) 5 9 sea
  forM_ (symbols r 0) $ \e ->
    box (toMap (sx e) - 2) (my + 23) (if sBoss e then 7 else 4) (if sBoss e then 8 else 6) vermilion
  box (toMap (px r) - 3) (my + 21) 6 12 paper

renderFieldWorld :: World -> Int -> Int -> IO ()
renderFieldWorld w camX _ = do
  let r = route w
      loc = place r
      t = clock w
      toScr x = x - camX
      lampItems = case lampPosition loc of
        Just (lx, ly) ->
          [(ly, whenVisible (toScr lx) $ do
            drawLamp (toScr lx) ly (loc `elem` lights r) t
            when (nearLamp r) $ drawPrompt (toScr lx) (ly - 72) "Z 点灯" t)]
        Nothing -> []
      relicItems = case relicPosition loc of
        Just (rx, ry) | loc `notElem` relics r ->
          [(ry, whenVisible (toScr rx) $ do
            drawRelic (toScr rx) ry t
            when (nearRelic r) $ drawPrompt (toScr rx) (ry - 46) "Z 調べる" t)]
        _ -> []
      npcItems =
        [ (npcY n, whenVisible (toScr (npcX n)) $ do
            let sc = perspective (npcY n) (if npcActor n < 5 then 75 else 72)
            actor (npcActor n) (toScr (npcX n)) (npcY n) (-sc) 0 (t + 11)
            when (nearPoint r (npcX n, npcY n) 76) $
              drawPrompt (toScr (npcX n)) (npcY n - 92) ("Z " ++ npcName n) t)
        | n <- fieldNpcs r
        ]
      enemyItems =
        [ (sy e, whenVisible (toScr (sx e)) $ do
            let baseS = if sBoss e then 106 else 74
                sc = perspective (sy e) baseS
            actor (5 + sKind e) (toScr (sx e)) (sy e) sc 0 (t + ident e * 19))
        | e <- symbols r t
        ]
      -- 5-Hero Expressive Caterpillar Party!
      ordered = if Akari `elem` party r
                  then Akari : filter (/= Akari) (party r)
                  else party r
      tr = trail w
      pose = if dashing w then 5 else if moving w then 1 else 0
      heroPos idx =
        if idx == 0 then (px r, py r, facing w)
        else
          let want = idx * 10
          in if length tr > want
               then tr !! want
               else (px r - facing w * (idx * 30), py r + (idx `mod` 2) * 6 - 3, facing w)
      playerItems =
        [ let (hx, hy, hf) = heroPos idx
              sc = perspective hy (if hid == Akari then 77 else 74)
              sxScr = toScr hx
          in (hy, whenVisible sxScr $ do
               when (moving w && (t + idx * 5) `mod` 14 < 10) $
                 vfx 6 sxScr (hy + 2) sea (if dashing w then 22 else 15) (t + idx * 5)
               actor (heroActorId hid) sxScr hy (hf * sc) pose (t + idx * 6))
        | (idx, hid) <- zip [0..] ordered
        ]
      exitItems =
        [ (370, when (toScr (worldWidth - 60) < 980) $
            label (toScr (worldWidth - 150)) 330 16 gold
              (case eastExit loc of
                 Just nextP -> let (_, n, _, _) = placeInfo nextP in n ++ " →"
                 Nothing    -> "世界地図へ →"))
        , (370, when (toScr 60 > -40) $
            label (toScr 24) 330 16 cyan
              (case westExit loc of
                 Just prevP -> let (_, n, _, _) = placeInfo prevP in "← " ++ n
                 Nothing    -> "← 世界地図へ"))
        ]
  forM_ (sortOn fst (lampItems ++ relicItems ++ npcItems ++ enemyItems ++ playerItems ++ exitItems)) snd
  where
    perspective y base = base * (570 + y) `div` 925
    whenVisible sxScr act = when (sxScr >= -120 && sxScr <= 1080) act

renderShop :: World -> Int -> IO ()
renderShop w sel = do
  let r = route w
      tier = weaponTier r
      cost = shopCost tier
      canBuy = tier < 3 && crowns r >= cost
  boxAlpha 0 0 960 540 0x0a131c 195
  box 160 116 640 294 ink
  box 160 116 640 2 gold
  label 192 134 22 gold "鍛 冶 屋   ／   全 員 の 武 具 強 化"
  label 580 138 18 sea ("所持金： " ++ show (crowns r) ++ " C")
  label 192 178 16 paper ("現在の装備段階： " ++ shopTierName tier)
  if tier >= 3
    then label 192 212 16 gold "すでに最高段階『蒼鐘の神器 (+3)』まで鍛え上げられている！"
    else label 192 212 16 cyan ("次の鍛造：" ++ shopTierName (tier + 1) ++ "  ／  費用 " ++ show cost ++ " クラウン")
  let btn y ix txt okCol = do
        box 192 y 576 42 (if sel == ix then 0x354a5c else deep)
        when (sel == ix) $ box 192 y 4 42 gold
        label 214 (y + 9) 18 (if sel == ix then okCol else soft) txt
  btn 262 0 (if tier >= 3 then "これ以上強化できません" else if canBuy then "全員の武器を鍛造する（" ++ show cost ++ " C）" else "クラウンが足りません（必要 " ++ show cost ++ " C）") (if canBuy then gold else vermilion)
  btn 316 1 "店を出る" paper
  footer "↑ ↓ 選択     Z / Enter 決定     X 戻る" w

renderMenu :: World -> Int -> IO ()
renderMenu w sel = do
  let r = route w
      forms = [FerryLine, BelfryWall, ReverseSpear, AzureDragon]
  boxAlpha 0 0 960 540 0x0a131c 205
  box 34 30 892 464 ink
  box 34 30 892 2 gold
  label 56 42 20 gold "蒼鐘戦記  ／  冒険の記録・五人陣形・閃き奥義"
  -- Left Top: Story Synopsis
  box 56 76 424 140 deep
  box 56 76 3 140 gold
  forM_ (zip [0..] (synopsisText r)) $ \(i, line) ->
    label 70 (86 + i * 28) 13 (if i == 3 then gold else paper) line
  -- Left Bottom: 4 Formations
  label 56 228 15 gold "陣形変更（↑↓で選択、Zで決定）"
  forM_ (zip [0..] forms) $ \(i, fm) -> do
    let fy = 254 + i * 56
        isCur = formation r == fm
        isSel = sel == i
    box 56 fy 424 48 (if isSel then 0x354a5c else deep)
    when isSel $ box 56 fy 4 48 gold
    label 70 (fy + 4) 15 (if isSel then gold else paper)
      (formationName fm ++ if isCur then "  【装備中】" else "")
    label 70 (fy + 25) 12 soft (formationDesc fm)
  -- Right: Up to 5 Party Members!
  label 500 76 15 gold ("仲間（" ++ show (length (party r)) ++ " / 5名）＆ 閃き奥義")
  forM_ (zip [0..] (party r)) $ \(i, hid) -> do
    let py0 = 102 + i * 74
    box 500 py0 404 66 deep
    portrait (heroActorId hid) 508 (py0 + 6) 54 255 True
    label 572 (py0 + 6) 17 paper (heroName hid)
    let roleTxt = case hid of
          Akari -> "剣・小剣・体術"
          Nagi  -> "鐘槌・斧・盾"
          Suzu  -> "水術・灯術・杖"
          Genji -> "槍・大剣・盾"
          Leila -> "弓・太陽術・小剣"
    label 646 (py0 + 8) 13 cyan roleTxt
    let hpMax = (case hid of Akari->98; Nagi->122; Suzu->92; Genji->116; Leila->96) + hpBonusFor r
    label 572 (py0 + 28) 13 sea ("最大HP " ++ show hpMax ++ "   武具 +" ++ show (weaponTier r))
    let heroSparks = filter (\m -> m `elem` learned r) $ case hid of
          Akari -> [Dawn, Tempest, FinalLetter]
          Nagi  -> [BellCrush, HighNabla]
          Suzu  -> [GrandHeal, Maelstrom]
          Genji -> [DragonSpear, AshMoonFlower]
          Leila -> [PhoenixArrow, MillionStars, SunBless]
        sparkStr = if null heroSparks then "閃き奥義：未習得"
                   else "奥義：" ++ unwords (map moveName (take 3 heroSparks))
    label 572 (py0 + 46) 12 gold sparkStr
  footer "↑ ↓ 陣形選択     Z / Enter 適用     X / C / Tab 戻る" w

renderTalk :: World -> Story -> Int -> IO ()
renderTalk w story n = do
  let t = clock w
      Page speaker line1 line2 = pages story !! n
      sc | story == Prologue = 0
         | story == Epilogue = 10
         | otherwise = let (_,_,_,s) = placeInfo (place (route w)) in s
  backdrop sc t
  when (story == BeforeBoss 1) $ actor 8 500 326 112 0 t
  when (story == BeforeBoss 2) $ actor 9 500 326 112 0 t
  when (story == BeforeBoss 3) $ actor 10 500 326 112 0 t
  when (story == BeforeBoss 9) $ actor 7 500 326 112 0 t
  foreground sc t 480 340
  let leftWho  | speaker == "スズ"   = Just 2
               | speaker == "レイラ" = Just 4
               | otherwise           = Just 0
      rightWho | speaker == "ゲンジ" = Just 3
               | speaker == "レイラ" = Just 1
               | otherwise           = Just 1
      leftActive  = speaker `elem` ["アカリ", "スズ", "レイラ"]
      rightActive = speaker `elem` ["ナギ", "ゲンジ"]
  when (story /= Prologue && story /= SanctumUnlock) $ do
    case leftWho of
      Just lw -> portrait lw 48 (if leftActive then -6 else 32) (if leftActive then 356 else 306) 255 False
      Nothing -> pure ()
    case rightWho of
      Just rw -> portrait rw (if rightActive then 556 else 602) (if rightActive then -6 else 32) (if rightActive then 356 else 306) 255 False
      Nothing -> pure ()
  boxAlpha 32 342 896 172 ink 240
  box 32 342 896 2 gold
  box 48 358 4 28 vermilion
  label 64 356 22 gold speaker
  label 60 396 20 paper line1
  label 60 434 18 soft line2
  label 734 478 16 soft (show (n + 1) ++ " / " ++ show (length (pages story)) ++ "       Z 次へ")

renderFallen :: Int -> IO ()
renderFallen t = do
  backdrop 20 t
  boxAlpha 130 144 700 242 ink 238
  box 130 144 700 2 vermilion
  label 174 172 18 gold "全 滅   ／   再 挑 戦"
  label 172 206 38 paper "七つの鐘は、まだ鳴り止んでいない。"
  label 174 274 18 soft "強打の予兆には、連携や『鐘楼砕き』『影縫い』で崩そう。"
  label 174 304 17 sea "街の鍛冶屋で武器を強化し、5人の仲間を揃えるとさらに有利！"
  label 174 344 18 gold "Z / Enter   全快で再戦        X   タイトルへ"

renderCredits :: World -> IO ()
renderCredits w = do
  let t = clock w
      r = route w
  backdrop 10 t
  foreground 10 t 480 340
  boxAlpha 38 62 500 412 ink 232
  box 38 62 4 412 gold
  label 68 84 15 gold "S E V E N   B E L L S   S A G A   /   F I N"
  label 64 118 44 paper "蒼海へ響く七つの鐘"
  label 68 184 19 soft "四つの国に朝日が戻り、灰鐘自由市の港に"
  label 68 214 19 paper "五人の英雄たちを乗せた舟が凱旋した。"
  label 68 260 17 sea  ("仲間になった英雄   " ++ show (length (party r)) ++ " / 5 名")
  label 68 288 17 cyan ("解放した蒼鐘       " ++ show (length (bells r)) ++ " / 3 ＋ 最終聖域")
  label 68 316 17 gold ("閃いた奥義         " ++ show (length (learned r)) ++ " / 12 種")
  label 68 344 17 paper ("武具鍛造段階       " ++ shopTierName (weaponTier r))
  label 68 424 16 soft "Z / Enter    タイトルへ"

footer :: String -> World -> IO ()
footer message w = do
  boxAlpha 0 502 960 38 ink 235
  box 0 502 960 1 deep
  label 22 510 15 soft message
  label 830 510 15 gold (if muted w then "M  消音" else "M  音声 ON")

drawPrompt :: Int -> Int -> String -> Int -> IO ()
drawPrompt x y txt frame = do
  let bob = (frame `div` 8) `mod` 4
  boxAlpha (x - 56) (y - bob) 136 24 ink 225
  box (x - 56) (y - bob) 136 2 gold
  label (x - 48) (y + 3 - bob) 13 gold txt

drawRelic :: Int -> Int -> Int -> IO ()
drawRelic x y frame = do
  let glow = (frame `div` 7) `mod` 3
  box (x - 12) (y - 16) 24 16 0x3b2c22
  box (x - 10) (y - 14) 20 12 0x7d5838
  box (x - 12) (y - 18) 24 4 gold
  box (x - 3) (y - 13) 6 6 (if glow == 0 then paper else cyan)
  vfx 6 x y cyan 18 frame

drawLamp :: Int -> Int -> Bool -> Int -> IO ()
drawLamp x y lit frame = do
  let tile dx dy w h color = box (x + dx) (y + dy) w h color
      glass = if lit then 0xffc357 else 0x48636b
  tile (-10) (-3) 22 5 0x26303a
  tile (-8) (-6) 16 5 0x58473f
  tile (-4) (-37) 8 32 0x403e42
  tile (-1) (-35) 2 29 0x93745c
  tile (-9) (-35) 18 4 0x534b49
  tile (-11) (-53) 22 18 0x2b3440
  tile (-8) (-51) 6 13 glass
  tile 1 (-51) 7 13 glass
  tile 2 (-50) 2 9 (if lit then 0xffeba6 else 0x849da2)
  when lit $ do
    tile (-5) (-42 - (frame `div` 9 `mod` 2)) 2 3 0xfff8bd
    tile 3 (-44) 3 6 0xffe998
  tile (-13) (-55) 26 3 0x625246
  tile (-10) (-57) 20 2 0xb68c61
  tile (-6) (-59) 12 2 0x806a51
  tile (-2) (-63) 4 5 0xc39a62
