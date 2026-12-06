module Screen (render) where

import Battle
  ( Formation(..), HeroId(..), Move(..), formationDesc, formationName, heroActorId
  , heroName, moveName, renderBattle
  )
import Control.Monad (forM_, when)
import Data.List (find, sortOn)
import Draw
import Journey
import MapData (MapId(..), SignBoard(..), mapDims, mapSigns, tileAt, tileSize)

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
  Title              -> renderTitle w
  Chapter loc timer  -> renderChapter loc timer t
  WorldMap sel       -> renderWorldMap w sel
  Walk               -> renderWalk w
  Shop sel           -> renderWalk w >> renderShop w sel
  Menu tab sel mSwap -> renderWalk w >> renderMenu w tab sel mSwap
  Talk story n       -> renderTalk w story n
  Skit sid idx       -> renderWalk w >> renderSkit w sid idx
  Fight _ b          -> renderBattle b t
  Fallen _           -> renderFallen t
  Credits            -> renderCredits w
  where t = clock w

renderTitle :: World -> IO ()
renderTitle w = do
  let t = clock w
  backdrop 0 t
  foreground 0 t 480 340
  boxAlpha 38 78 510 242 ink 198
  box 38 78 4 242 gold
  label 64 92 14 gold "A S H E N   R I N G   C H R O N I C L E S"
  label 62 120 62 ink "蒼鐘のイストリア"
  label 60 117 62 paper "蒼鐘のイストリア"
  box 64 202 350 2 gold
  label 64 218 18 paper "何でも屋の幼馴染ふたりと、八人の仲間が抗う大陸叙事詩。"
  label 64 248 15 soft "見下ろし2D街＆広大フィールド ／ 全8名パーティ（4名入替）"
  label 64 276 14 sea  "ロマサガ3式半透明バトル ／ テイルズ風スキット（Tキー）"
  let option y ix txt = do
        box 64 y 230 39 (if titleChoice w == ix then gold else ink)
        label 82 (y + 5) 21 (if titleChoice w == ix then ink else soft) txt
  option 344 0 "はじめから"
  when (checkpoint w /= Nothing) (option 390 1 "つづきから")
  footer "↑↓←→ 自由移動   Z 決定   T スキット   Q 世界地図   C/Tab 8人編成" w

renderChapter :: Place -> Int -> Int -> IO ()
renderChapter loc timer t = do
  let (nation, name, sub, sc) = placeInfo loc
  backdrop sc t
  boxAlpha 0 0 960 540 0x0a131c 195
  box 160 198 640 2 gold
  box 160 338 640 2 gold
  label 180 214 19 gold (nation ++ "   ／   A S H E N   R I N G")
  label 180 246 44 paper name
  label 180 302 20 soft sub
  when (timer > 18) $
    label 650 356 15 gold "Z / Enter  スキップ"

renderWorldMap :: World -> Int -> IO ()
renderWorldMap w sel = do
  let r = route w
      t = clock w
      cur = worldNodes !! (sel `mod` length worldNodes)
  backdrop 11 t
  boxAlpha 0 0 960 54 0x0c1926 215
  box 0 53 960 2 gold
  label 24 12 22 gold "アルカディア大陸  ／  WORLD MAP"
  label 350 16 16 paper ("停止した蒼鐘： " ++ show (length (bells r)) ++ " / 3     仲間： " ++ show (length (party r)) ++ " / 8     " ++ show (crowns r) ++ " C")
  forM_ (zip [0..] worldNodes) $ \(i, n) -> do
    let isSel = i == (sel `mod` length worldNodes)
        locked = mnNeed3 n && not (sanctumOpen r)
        cleared = case mnPlace n of
          MapMistria -> 1 `elem` bells r
          MapGalva   -> 2 `elem` bells r
          MapSolaris -> 3 `elem` bells r
          _          -> False
        x = mnX n; y = mnY n
        pulse = if isSel then (t `div` 5) `mod` 4 else 0
        dotCol | locked  = 0x607080
               | isSel   = gold
               | cleared = sea
               | otherwise = paper
    box (x - 10 - pulse) (y - 10 - pulse) (20 + pulse * 2) (20 + pulse * 2) (if isSel then vermilion else ink)
    box (x - 7) (y - 7) 14 14 dotCol
    boxAlpha (x - 68) (y + 14) 136 22 0x0c1a28 215
    box (x - 68) (y + 14) 136 1 (if isSel then gold else deep)
    label (x - 62) (y + 17) 12 (if locked then soft else if isSel then gold else paper)
      (mnNation n ++ if cleared then " ★" else if locked then " [封印]" else "")
    when isSel $ do
      let bob = (t `div` 6) `mod` 4
      label (x - 10) (y - 34 - bob) 20 gold "▼"
  boxAlpha 24 446 912 80 0x0c1a28 230
  box 24 446 912 2 gold
  label 42 456 20 gold (mnNation cur ++ "  —  " ++ mnTitle cur)
  let lockedCur = mnNeed3 cur && not (sanctumOpen r)
  label 42 486 16 (if lockedCur then vermilion else paper)
    (if lockedCur then "【封印中】北・東・南の三国の『蒼鐘』をすべて停止すると渡航できます！" else mnDesc cur)
  label 646 490 14 cyan "←→↑↓ 行先選択   Z 渡航   X/Q 戻る"

-- ============================================================================
-- TRUE 2D TOP-DOWN TILEMAP EXPLORATION (4-Direction Free Camera & Buildings!)
-- ============================================================================

renderWalk :: World -> IO ()
renderWalk w = do
  let r = route w
      loc = place r
      t = clock w
      (mw, mh) = mapDims loc
      mapW = mw * tileSize
      mapH = mh * tileSize
      camX = max 0 (min (mapW - 960) (px r - 480))
      camY = max 0 (min (mapH - 540) (py r - 270))
      (nation, areaName, _, _) = placeInfo loc

  -- 1. Render visible 2D Tilemap viewport
  renderTileMap loc (sanctumOpen r) camX camY t

  -- 2. Render Shop & Town Signboards
  forM_ (mapSigns loc) $ \sb -> do
    let sxScr = sbX sb * tileSize - camX
        syScr = sbY sb * tileSize - camY + 12
    when (sxScr >= -120 && sxScr <= 1040 && syScr >= -40 && syScr <= 540) $ do
      boxAlpha sxScr syScr 86 22 0x101c28 215
      box sxScr syScr 86 2 (sbColor sb)
      label (sxScr + 6) (syScr + 3) 13 (sbColor sb) (sbText sb)

  -- 3. Render Y-sorted Relics, NPCs, 2D Roaming Monsters, and 4-Hero Caterpillar Party!
  renderEntities2D w camX camY

  -- 4. Top-Left Location Card
  boxAlpha 14 12 248 52 ink 220
  box 14 12 4 52 gold
  label 28 16 12 gold (nation ++ if isTown loc then "  [街]" else "  [オープンフィールド]")
  label 28 34 20 paper areaName

  -- 5. Top-Center Objective & Crowns
  boxAlpha 272 12 430 42 ink 215
  label 284 16 13 gold ("目的：" ++ take 28 (objectiveText r))
  label 284 34 12 sea ("所持金 " ++ show (crowns r) ++ "C   武具 +" ++ show (weaponTier r) ++ "   仲間 " ++ show (length (party r)) ++ "/8   蒼鐘 " ++ show (length (bells r)) ++ "/3")

  -- 6. Real 2D Top-Down Mini-Map (top-right!)
  renderMiniMap2D r

  -- 7. Tales-style Skit Notification Pill
  case availableSkit r of
    Just sk -> do
      let pulse = (t `div` 12) `mod` 2
      boxAlpha 16 456 320 36 (if pulse == 0 then 0x1a3652 else 0x12263c) 235
      box 16 456 4 36 gold
      box 16 456 320 1 gold
      label 28 464 15 gold ("[T] スキット：「" ++ skTitle sk ++ "」")
    Nothing -> pure ()

  let prompt
        | Just npc <- nearNpc r = "Z / Enter   " ++ npcName npc
        | Just _   <- nearRelic r = "Z / Enter   古の星核片を調べる（全員HP＋15＆40C）"
        | otherwise = "↑↓←→/WASD 自由移動   Shift ダッシュ   Q 世界地図   C/Tab 8人編成・陣形"
  footer prompt w

renderTileMap :: Place -> Bool -> Int -> Int -> Int -> IO ()
renderTileMap loc sOpen camX camY frame = do
  let (mw, mh) = mapDims loc
      tx0 = max 0 (camX `div` tileSize)
      ty0 = max 0 (camY `div` tileSize)
      tx1 = min (mw - 1) ((camX + 960) `div` tileSize + 1)
      ty1 = min (mh - 1) ((camY + 540) `div` tileSize + 1)
  forM_ [ty0 .. ty1] $ \ty ->
    forM_ [tx0 .. tx1] $ \tx -> do
      let tid = tileAt loc sOpen tx ty
      drawTile tid (tx * tileSize - camX) (ty * tileSize - camY) frame

renderEntities2D :: World -> Int -> Int -> IO ()
renderEntities2D w camX camY = do
  let r = route w
      loc = place r
      t = clock w
      toScrX x = x - camX
      toScrY y = y - camY
      relicItems =
        [ let (rx, ry) = tileCenter tx ty
          in (ry, whenVis (toScrX rx) (toScrY ry) $ do
               drawRelic (toScrX rx) (toScrY ry) t
               when (nearPoint r (rx, ry) 60) $ drawPrompt (toScrX rx) (toScrY ry - 44) "Z 調べる" t)
        | loc == MapOverworld
        , (rid, tx, ty) <- overworldRelics
        , rid `notElem` relics r
        ]
      (mw, _) = mapDims loc
      mapW = mw * tileSize
      npcItems =
        [ (npcY n, whenVis (toScrX (npcX n)) (toScrY (npcY n)) $ do
            let dir = if nearPoint r (npcX n, npcY n) 130
                        then (if px r < npcX n then -64 else 64)
                        else (if npcX n < mapW `div` 2 then 64 else -64)
            actor (npcActor n) (toScrX (npcX n)) (toScrY (npcY n)) dir 0 (t + npcX n `mod` 37)
            when (nearPoint r (npcX n, npcY n) 72) $
              drawPrompt (toScrX (npcX n)) (toScrY (npcY n) - 74) ("Z " ++ npcName n) t)
        | n <- fieldNpcs r
        ]
      enemyItems =
        [ (sy e, whenVis (toScrX (sx e)) (toScrY (sy e)) $ do
            let sc = if sBoss e then 88 else 64
            actor (8 + sKind e) (toScrX (sx e)) (toScrY (sy e)) sc 0 (t + ident e * 19))
        | e <- symbols r t
        ]
      active4 = take 4 (party r)
      tr = trail w
      pose = if dashing w then 5 else if moving w then 1 else 0
      heroPos idx =
        if idx == 0 then (px r, py r, facing w)
        else
          let want = idx * 9
          in if length tr > want
               then tr !! want
               else (px r - facing w * (idx * 24), py r, facing w)
      playerItems =
        [ let (hx, hy, hf) = heroPos idx
              sxScr = toScrX hx
              syScr = toScrY hy
          in (hy, whenVis sxScr syScr $ do
               actor (heroActorId hid) sxScr syScr (hf * 66) pose (t + idx * 6))
        | (idx, hid) <- zip [0..] active4
        ]
  forM_ (sortOn fst (relicItems ++ npcItems ++ enemyItems ++ playerItems)) snd
  where
    whenVis sx sy act = when (sx >= -96 && sx <= 1056 && sy >= -96 && sy <= 636) act

-- Real 2D Top-Down Mini-Map (shows water, roads, buildings, towns, monsters, player!)
renderMiniMap2D :: Route -> IO ()
renderMiniMap2D r = do
  let loc = place r
      (mw, mh) = mapDims loc
      sOpen = sanctumOpen r
      cell = if loc == MapOverworld then 3 else 4
      mmW = mw * cell
      mmH = mh * cell
      ox = 946 - mmW
      oy = 12
  boxAlpha (ox - 4) (oy - 4) (mmW + 8) (mmH + 8) 0x0a1420 220
  box (ox - 4) (oy - 4) (mmW + 8) 2 gold
  forM_ [0 .. mh - 1] $ \ty ->
    forM_ [0 .. mw - 1] $ \tx -> do
      let tid = tileAt loc sOpen tx ty
          col = case tid of
            3  -> 0x1e6080
            1  -> 0xb59b70
            2  -> 0x7c8e9c
            4  -> 0xd4a36a
            5  -> 0x1e4d30
            6  -> 0xd8b46c
            7  -> 0x4b5a66
            8  -> 0x5c7288
            11 -> 0xb84848
            12 -> 0x3b6c94
            13 -> 0xffd27a
            14 -> 0x7ce6f0
            15 -> 0xffd86b
            _  -> 0x3b7a4c
      box (ox + tx * cell) (oy + ty * cell) cell cell col
  -- Monsters on minimap
  forM_ (symbols r 0) $ \e -> do
    let ex = ox + (sx e `div` tileSize) * cell
        ey = oy + (sy e `div` tileSize) * cell
    box ex ey (if sBoss e then cell + 2 else cell) (if sBoss e then cell + 2 else cell) vermilion
  -- Player dot (bright white-gold)
  let ptx = ox + (px r `div` tileSize) * cell
      pty = oy + (py r `div` tileSize) * cell
  box (ptx - 1) (pty - 1) (cell + 2) (cell + 2) 0xffffff

-- Tales-Style Skit Overlay
renderSkit :: World -> Int -> Int -> IO ()
renderSkit _ sid idx = case find ((== sid) . skId) allSkits of
  Nothing -> pure ()
  Just sk -> do
    let curLine = skLines sk !! (idx `mod` max 1 (length (skLines sk)))
        cast = skCast sk
        nC = length cast
        cardW = 196
        gap = 18
        totalW = nC * cardW + max 0 (nC - 1) * gap
        startX = (960 - totalW) `div` 2
    boxAlpha 0 0 960 540 0x07111c 195
    boxAlpha 220 26 520 38 0x12263e 235
    box 220 26 520 2 gold
    label 246 34 18 gold ("✦ スキット  ／  「" ++ skTitle sk ++ "」")
    forM_ (zip [0..] cast) $ \(i, hid) -> do
      let cx = startX + i * (cardW + gap)
          isSpk = hid == skSpeaker curLine
          cy = if isSpk then 88 else 110
          borderCol = if isSpk then gold else deep
      boxAlpha cx cy cardW 210 0x102236 235
      box (cx - 2) (cy - 2) (cardW + 4) 2 borderCol
      box (cx - 2) (cy + 210) (cardW + 4) 2 borderCol
      box (cx - 2) cy 2 210 borderCol
      box (cx + cardW) cy 2 210 borderCol
      portrait (heroActorId hid) (cx + 12) (cy + 8) (cardW - 24) (if isSpk then 255 else 155) True
      boxAlpha cx (cy + 176) cardW 34 0x0a1624 235
      label (cx + 14) (cy + 183) 17 (if isSpk then gold else soft) (heroName hid)
    boxAlpha 48 338 864 166 0x0e1d2e 242
    box 48 338 864 2 gold
    box 64 354 4 28 vermilion
    label 80 352 22 gold (heroName (skSpeaker curLine))
    label 74 394 20 paper (skLine1 curLine)
    label 74 430 18 soft (skLine2 curLine)
    label 670 472 15 soft (show (idx + 1) ++ " / " ++ show (length (skLines sk)) ++ "     Z 次へ   X 閉じる")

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

renderMenu :: World -> Int -> Int -> Maybe Int -> IO ()
renderMenu w tab sel mSwap = do
  let r = route w
      forms = [FerryLine, BelfryWall, ReverseSpear, AzureDragon]
  boxAlpha 0 0 960 540 0x0a131c 210
  box 28 24 904 472 ink
  box 28 24 904 2 gold
  label 50 36 19 gold "銀星堂・旅の記録  ／  陣形変更 ＆ 8人パーティ入れ替え"
  label 606 40 13 cyan "←→ で左(陣形)／右(メンバー入替)を切替"

  box 50 70 400 134 deep
  box 50 70 3 134 gold
  forM_ (zip [0..] (synopsisText r)) $ \(i, line) ->
    label 62 (78 + i * 28) 12 (if i == 3 then gold else paper) line

  label 50 218 15 (if tab == 0 then gold else soft) "陣形変更"
  forM_ (zip [0..] forms) $ \(i, fm) -> do
    let fy = 242 + i * 58
        isCur = formation r == fm
        isSel = tab == 0 && sel == i
    box 50 fy 400 50 (if isSel then 0x354a5c else deep)
    when isSel $ box 50 fy 4 50 gold
    label 64 (fy + 5) 15 (if isSel then gold else paper)
      (formationName fm ++ if isCur then "  【装備中】" else "")
    label 64 (fy + 26) 12 soft (formationDesc fm)

  label 470 70 15 (if tab == 1 then gold else soft)
    "パーティ編成（上4名＝戦闘参加 ／ 下4名＝控え   Zで2人選んで入替）"
  forM_ (zip [0..] (party r)) $ \(i, hid) -> do
    let py0 = 96 + i * 48
        isActive4 = i < 4
        isSel = tab == 1 && sel == i
        isPick = mSwap == Just i
        bg | isPick = 0x523b26
           | isSel  = 0x354a5c
           | isActive4 = 0x1c3144
           | otherwise = 0x14212d
    box 470 py0 442 44 bg
    when (isSel || isPick) $ box 470 py0 4 44 (if isPick then vermilion else gold)
    portrait (heroActorId hid) 478 (py0 + 4) 36 255 True
    label 522 (py0 + 4) 16 (if isPick then vermilion else if isSel then gold else paper)
      (heroName hid ++ if isActive4 then " [戦闘]" else " [控え]")
    let roleTxt = case hid of
          Ren    -> "剣・小剣・体術"
          Mizuki -> "水術・灯術・杖"
          Celes  -> "弓・太陽術・小剣"
          Gald   -> "槍・大剣・盾"
          Lize   -> "槌・斧・盾"
          Kain   -> "双短剣・細剣・体術"
          Fiona  -> "水術・太陽術・杖"
          Vargas -> "大斧・大剣・槍"
    label 654 (py0 + 6) 12 cyan roleTxt
    let hpMax = (case hid of Ren->112; Mizuki->96; Celes->94; Gald->128; Lize->118; Kain->104; Fiona->92; Vargas->132) + hpBonusFor r
    label 522 (py0 + 24) 12 sea ("HP " ++ show hpMax ++ "  武具+" ++ show (weaponTier r))
    let heroSparks = filter (\m -> m `elem` learned r) $ case hid of
          Ren    -> [Dawn, Tempest, FinalLetter]
          Mizuki -> [GrandHeal, Maelstrom]
          Celes  -> [PhoenixArrow, MillionStars, SunBless]
          Gald   -> [DragonSpear, AshMoonFlower]
          Lize   -> [BellCrush, HighNabla]
          Kain   -> [FinalLetter, Dawn]
          Fiona  -> [Maelstrom, SunBless]
          Vargas -> [HighNabla, AshMoonFlower, DragonSpear]
    label 654 (py0 + 24) 12 gold (if null heroSparks then "閃き奥義：未習得" else "奥義：" ++ unwords (map moveName (take 2 heroSparks)))
  footer "←→ タブ切替   ↑↓ 選択   Z 適用／メンバー入替   X / C / Tab 戻る" w

renderTalk :: World -> Story -> Int -> IO ()
renderTalk w story n = do
  let t = clock w
      Page speaker line1 line2 = pages story !! n
      sc | story == Prologue = 0
         | story == Epilogue = 10
         | otherwise = let (_,_,_,s) = placeInfo (place (route w)) in s
  backdrop sc t
  when (story == BeforeBoss 1) $ actor 11 500 326 112 0 t
  when (story == BeforeBoss 2) $ actor 12 500 326 112 0 t
  when (story == BeforeBoss 3) $ actor 13 500 326 112 0 t
  when (story == BeforeBoss 9) $ actor 10 500 326 112 0 t
  foreground sc t 480 340
  let speakerId = case speaker of
        "レン"     -> Just 0
        "ミズキ"   -> Just 1
        "セレス"   -> Just 2
        "ガルド"   -> Just 3
        "リゼ"     -> Just 4
        "カイン"   -> Just 5
        "フィオナ" -> Just 6
        "バルガス" -> Just 7
        _          -> Nothing
      leftWho = case speakerId of
        Just sid | sid /= 1 -> sid
        _                   -> 0
      rightWho = 1
      leftActive  = speakerId == Just leftWho
      rightActive = speakerId == Just rightWho
  when (story /= Prologue && story /= SanctumUnlock) $ do
    portrait leftWho  48  (if leftActive then -6 else 32)  (if leftActive then 356 else 306) 255 False
    portrait rightWho (if rightActive then 556 else 602) (if rightActive then -6 else 32) (if rightActive then 356 else 306) 255 False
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
  label 172 206 38 paper "まだ終わらせるわけにはいかない。"
  label 174 274 18 soft "強打の予兆には、連携や『鐘楼砕き』『影縫い』で崩そう。"
  label 174 304 17 sea "街の鍛冶屋で武器を強化し、8人から最適な4名を編成しよう！"
  label 174 344 18 gold "Z / Enter   全快で再戦        X   タイトルへ"

renderCredits :: World -> IO ()
renderCredits w = do
  let t = clock w
      r = route w
  backdrop 10 t
  foreground 10 t 480 340
  boxAlpha 38 62 520 412 ink 232
  box 38 62 4 412 gold
  label 68 84 15 gold "A S H E N   R I N G   C H R O N I C L E S   /   F I N"
  label 64 118 42 paper "蒼鐘のイストリア"
  label 68 182 19 soft "灰鐘の街へ戻ったレンとミズキ、そして仲間たち。"
  label 68 212 19 paper "何でも屋《銀星堂》の新たな日々が始まる。"
  label 68 256 17 sea  ("集まった仲間       " ++ show (length (party r)) ++ " / 8 名")
  label 68 284 17 cyan ("視聴したスキット   " ++ show (length (seenSkits r)) ++ " / " ++ show (length allSkits) ++ " 話")
  label 68 312 17 gold ("閃いた奥義         " ++ show (length (learned r)) ++ " / 12 種")
  label 68 340 17 paper ("武具鍛造段階       " ++ shopTierName (weaponTier r))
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
