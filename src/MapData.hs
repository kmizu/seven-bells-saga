module MapData
  ( MapId(..), SignBoard(..), WarpPoint(..)
  , tileSize, mapDims, tileAt, isWalkable, mapSigns, mapWarps, mapBiomeBattleScene
  ) where

data MapId
  = MapAshbell
  | MapMistria
  | MapGalva
  | MapSolaris
  | MapOverworld
  deriving (Eq, Ord, Read, Show, Enum, Bounded)

data SignBoard = SignBoard
  { sbX     :: Int   -- tile X
  , sbY     :: Int   -- tile Y
  , sbText  :: String
  , sbColor :: Int
  } deriving (Eq, Show)

data WarpPoint = WarpPoint
  { wpX       :: Int   -- tile X
  , wpY       :: Int   -- tile Y
  , wpRadius  :: Int   -- pixel radius
  , wpDest    :: MapId
  , wpDestTX  :: Int
  , wpDestTY  :: Int
  , wpLabel   :: String
  } deriving (Eq, Show)

tileSize :: Int
tileSize = 48

mapDims :: MapId -> (Int, Int)
mapDims MapOverworld = (56, 40)
mapDims _            = (32, 22)

isWalkable :: Int -> Bool
isWalkable t = t `elem` [0, 1, 2, 4, 6, 8, 9, 13, 14, 15]

-- Battle backdrop scene (12..20) matching the player's current biome!
mapBiomeBattleScene :: MapId -> Int -> Int -> Int
mapBiomeBattleScene MapOverworld tx ty
  | tx >= 26 && tx <= 33 && ty >= 17 && ty <= 24 = 20  -- Abyssal Sanctum Island
  | ty >= 28 && tx >= 20                         = 17  -- Solaris Golden Desert
  | tx >= 38                                     = 19  -- Galva Rocky Canyon
  | ty <= 15                                     = 15  -- Mistria Highland Forest
  | otherwise                                    = 13  -- Ashbell Grasslands
mapBiomeBattleScene MapAshbell _ _ = 13
mapBiomeBattleScene MapMistria _ _ = 15
mapBiomeBattleScene MapGalva   _ _ = 19
mapBiomeBattleScene MapSolaris _ _ = 17

-- Helper: rectangular building with 2 roof rows (roofId), 1 wall row (10), and a doorway (13)
buildingTile :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Maybe Int
buildingTile bx by bw bh roofId doorX tx ty
  | tx >= bx && tx < bx + bw && ty >= by && ty < by + bh =
      if ty < by + bh - 1 then Just roofId
      else if tx == doorX then Just 13
      else Just 10
  | otherwise = Nothing

firstJust :: [Maybe a] -> Maybe a
firstJust []            = Nothing
firstJust (Just x : _)  = Just x
firstJust (Nothing : r) = firstJust r

tileAt :: MapId -> Bool -> Int -> Int -> Int
tileAt mid sOpen tx ty
  | tx < 0 || ty < 0 || tx >= w || ty >= h = 7
  | otherwise = case mid of
      MapAshbell   -> tileAshbell tx ty
      MapMistria   -> tileMistria tx ty
      MapGalva     -> tileGalva tx ty
      MapSolaris   -> tileSolaris tx ty
      MapOverworld -> tileOverworld sOpen tx ty
  where (w, h) = mapDims mid

-- ============================================================================
-- 1. 灰鐘自由市 (Ashbell Free City — 32x22 Top-Down Harbor Town)
-- ============================================================================
tileAshbell :: Int -> Int -> Int
tileAshbell tx ty
  | tx == 0 || tx == 31 || ty == 0 = 5
  | ty == 21 && tx >= 14 && tx <= 17 = 14 -- South Gate to Grasslands!
  | ty == 21 = 3                          -- Harbor water along south edge
  | ty == 20 && tx >= 14 && tx <= 17 = 4  -- Wooden bridge out of town
  | ty == 20 = 3
  | Just b <- firstJust
      [ buildingTile 4  3 5 4 12 6  tx ty -- 何でも屋《銀星堂》
      , buildingTile 13 3 5 3 11 15 tx ty -- 港湾組合の民家
      , buildingTile 21 3 6 4 11 23 tx ty -- 渡し守の宿
      , buildingTile 4  12 6 4 12 6 tx ty -- 港の酒場
      , buildingTile 22 12 6 4 11 24 tx ty -- 灰鐘鍛冶屋
      ] = b
  | tx >= 14 && tx <= 17 && ty >= 7 && ty <= 19 = 2  -- Main North-South Cobblestone Ave
  | ty >= 8 && ty <= 10 && tx >= 3 && tx <= 28 = 2   -- Main East-West Cobblestone Ave
  | tx >= 13 && tx <= 18 && ty >= 10 && ty <= 13 = 2 -- Central Plaza
  | tx == 15 && ty == 11 = 15                        -- Central Bell Fountain Monument
  | (tx == 2 || tx == 29) && ty `mod` 3 == 0 = 5     -- Town trees
  | ty >= 17 && ty <= 18 && (tx >= 4 && tx <= 10 || tx >= 21 && tx <= 27) = 9 -- Flowerbeds!
  | otherwise = 0

-- ============================================================================
-- 2. 翠霧の公国・ミストリア (Mistria — 32x22 Forest & Canal Town)
-- ============================================================================
tileMistria :: Int -> Int -> Int
tileMistria tx ty
  | tx == 0 || tx == 31 || ty == 0 = 5
  | ty == 21 && tx >= 14 && tx <= 17 = 14 -- South Gate to Northern Highlands!
  | ty == 21 = 5
  | ty >= 11 && ty <= 12 && not (tx >= 14 && tx <= 17) && not (tx >= 5 && tx <= 7) = 3 -- Misty Canal
  | ty >= 11 && ty <= 12 && (tx >= 14 && tx <= 17 || tx >= 5 && tx <= 7) = 4           -- Wooden Bridges
  | Just b <- firstJust
      [ buildingTile 4  3 6 4 12 6  tx ty -- 翠霧の宿
      , buildingTile 21 3 6 4 12 23 tx ty -- 灯守の礼拝堂
      , buildingTile 4  15 5 4 12 6 tx ty -- 漁師の家
      , buildingTile 22 15 6 4 12 24 tx ty -- 霧見の倉庫
      ] = b
  | tx >= 14 && tx <= 17 && ty >= 4 && ty <= 20 = 2
  | ty >= 8 && ty <= 9 && tx >= 4 && tx <= 27 = 2
  | ty >= 14 && ty <= 14 && tx >= 4 && tx <= 27 = 1
  | tx == 15 && ty == 5 = 15
  | (tx + ty) `mod` 7 == 0 && ty >= 14 && tx >= 10 && tx <= 13 = 9
  | otherwise = 0

-- ============================================================================
-- 3. 鉄鎖国ガルヴァ (Galva — 32x22 Stone Fortress & Foundry Town)
-- ============================================================================
tileGalva :: Int -> Int -> Int
tileGalva tx ty
  | tx == 0 || tx == 31 || ty == 0 = 7
  | ty == 21 && tx >= 14 && tx <= 17 = 14 -- South Gate to Eastern Canyon!
  | ty == 21 = 7
  | tx >= 26 && ty >= 14 && ty <= 20 = 3  -- Pirate Dock Canal
  | tx >= 24 && tx <= 25 && ty >= 15 && ty <= 19 = 4 -- Pier Dock
  | Just b <- firstJust
      [ buildingTile 4  3 6 4 11 6  tx ty -- ガルヴァ鍛冶屋
      , buildingTile 13 3 6 4 12 15 tx ty -- 水門管理棟
      , buildingTile 22 3 6 4 11 24 tx ty -- 傭兵ギルド
      , buildingTile 4  13 6 4 12 6 tx ty -- 職人の宿舎
      ] = b
  | tx >= 14 && tx <= 17 && ty >= 7 && ty <= 20 = 8
  | ty >= 8 && ty <= 11 && tx >= 3 && tx <= 27 = 8
  | ty >= 16 && ty <= 18 && tx >= 4 && tx <= 24 = 2
  | otherwise = 2

-- ============================================================================
-- 4. 白砂の学術都市・ソラリス (Solaris — 32x22 Golden Oasis City)
-- ============================================================================
tileSolaris :: Int -> Int -> Int
tileSolaris tx ty
  | tx == 0 || tx == 31 || ty == 0 = 7
  | ty == 21 && tx >= 14 && tx <= 17 = 14 -- South Gate to Golden Desert!
  | ty == 21 = 6
  | tx >= 12 && tx <= 19 && ty >= 9 && ty <= 13 && not (tx >= 15 && tx <= 16) = 3 -- Central Oasis Pond!
  | tx >= 15 && tx <= 16 && ty >= 9 && ty <= 13 = 4 -- Oasis Bridge
  | Just b <- firstJust
      [ buildingTile 4  3 6 4 11 6  tx ty -- オアシス宿
      , buildingTile 21 3 6 4 11 23 tx ty -- 太陽の鍛冶工房
      , buildingTile 4  14 6 4 12 6 tx ty -- 星見の学術院
      , buildingTile 22 14 6 4 12 24 tx ty -- 天文台
      ] = b
  | tx >= 14 && tx <= 17 && ty >= 5 && ty <= 20 = 2
  | ty >= 7 && ty <= 8 && tx >= 4 && tx <= 27 = 2
  | ty >= 18 && ty <= 19 && tx >= 4 && tx <= 27 = 2
  | (tx == 11 || tx == 20) && (ty == 9 || ty == 13) = 9 -- Oasis palms/flowers
  | otherwise = 6

-- ============================================================================
-- 5. アルカディア広域フィールド (56x40 Vast Open World with 4 Biomes + Towns!)
-- ============================================================================
tileOverworld :: Bool -> Int -> Int -> Int
tileOverworld sOpen tx ty
  -- Outer ocean / mountain border
  | tx <= 1 || tx >= 54 || ty <= 1 || ty >= 38 = 3
  -- Central Azure Sea & Abyssal Sanctum Island (x=23..35, y=15..25)
  | tx >= 27 && tx <= 31 && ty >= 18 && ty <= 22 = if tx == 29 && ty == 20 then 15 else 8
  | sOpen && tx >= 22 && tx <= 26 && ty >= 20 && ty <= 21 = 4 -- Celestial Bridge unlocks!
  | tx >= 23 && tx <= 35 && ty >= 15 && ty <= 25 = 3
  -- Northern River & Wooden Bridge (y=13, x=2..23)
  | ty == 13 && tx >= 2 && tx <= 22 && not (tx >= 11 && tx <= 13) = 3
  | ty == 13 && tx >= 11 && tx <= 13 = 4
  -- Town Entrances (visible miniature town gates + roofs right on the overworld!)
  | Just b <- firstJust
      [ buildingTile 9  23 3 3 11 10 tx ty -- 灰鐘自由市 (SW Grasslands)
      , buildingTile 19 6  3 3 12 20 tx ty -- 翠霧の街ミストリア (North)
      , buildingTile 45 18 3 3 11 46 tx ty -- 鉄鎖国ガルヴァ (East)
      , buildingTile 27 32 3 3 11 28 tx ty -- 白砂の都ソラリス (South)
      ] = b
  -- Ancient Bell Ruins Monuments (3 Regional Boss Arenas!)
  | (tx == 33 && ty == 6) || (tx == 50 && ty == 12) || (tx == 44 && ty == 34) = 15
  | (abs (tx - 33) <= 2 && abs (ty - 6) <= 2)
 || (abs (tx - 50) <= 2 && abs (ty - 12) <= 2)
 || (abs (tx - 44) <= 2 && abs (ty - 34) <= 2) = 8
  -- Winding Continental Highways (connecting all 4 towns & 3 bell ruins!)
  | tx >= 10 && tx <= 12 && ty >= 9 && ty <= 28 = 1   -- West Highway (Ashbell <-> North Bridge)
  | ty >= 9 && ty <= 10 && tx >= 11 && tx <= 33 = 1   -- North Highway (Bridge <-> Mistria <-> Bell 1)
  | ty >= 26 && ty <= 27 && tx >= 10 && tx <= 28 = 1  -- South-West Road (Ashbell -> Solaris)
  | tx >= 28 && tx <= 29 && ty >= 26 && ty <= 35 = 1  -- South Road to Solaris
  | ty >= 34 && ty <= 35 && tx >= 28 && tx <= 44 = 1  -- Desert Road (Solaris -> Bell 3)
  | tx >= 38 && tx <= 39 && ty >= 12 && ty <= 35 = 1  -- East Highway (North <-> Galva <-> Desert)
  | ty >= 20 && ty <= 21 && tx >= 38 && tx <= 47 = 1  -- Galva Entrance Road
  | tx >= 49 && tx <= 50 && ty >= 12 && ty <= 21 = 1  -- Galva -> Bell 2 Road
  | tx >= 18 && tx <= 22 && ty >= 20 && ty <= 21 = 1  -- Sanctum Bridge Approach
  -- Natural Biome Features (Forests, Mountains, Flower Meadows, Desert)
  | ty >= 28 && tx >= 20 = 6                          -- Southern Golden Desert (Solaris)
  | tx >= 40 && ty <= 27 =
      if (tx + ty * 3) `mod` 7 == 0 then 7 else 8     -- Eastern Rocky Highlands (Galva)
  | ty <= 12 =
      if (tx * 5 + ty * 7) `mod` 6 == 0 then 5 else 0 -- Northern Misty Pine Forest (Mistria)
  | (tx * 7 + ty * 11) `mod` 13 == 0 && ty >= 15 && tx <= 20 = 5 -- Scattered Grassland Woods
  | (tx * 3 + ty * 5) `mod` 11 == 0 && ty >= 18 && tx <= 22 = 9  -- Wildflower Meadows!
  | otherwise = 0

-- Hanging Shop & Landmark Signboards!
mapSigns :: MapId -> [SignBoard]
mapSigns MapAshbell =
  [ SignBoard 5  2 "銀星堂"   0xffe082
  , SignBoard 22 2 "宿屋"     0x81d8c3
  , SignBoard 23 11 "鍛冶屋"  0xf0806c
  , SignBoard 5  11 "酒場"    0xf4c06c
  , SignBoard 15 20 "▼ 草原へ" 0x7ce6f0
  ]
mapSigns MapMistria =
  [ SignBoard 5  2 "翠霧の宿" 0x81d8c3
  , SignBoard 22 2 "礼拝堂"   0x7ce6f0
  , SignBoard 15 20 "▼ 高原へ" 0x7ce6f0
  ]
mapSigns MapGalva =
  [ SignBoard 5  2 "鍛冶屋"   0xf0806c
  , SignBoard 14 2 "管理棟"   0xf4c06c
  , SignBoard 15 20 "▼ 渓谷へ" 0x7ce6f0
  ]
mapSigns MapSolaris =
  [ SignBoard 5  2 "オアシス宿" 0x81d8c3
  , SignBoard 22 2 "太陽鍛冶"   0xf0806c
  , SignBoard 5  13 "学術院"    0x7ce6f0
  , SignBoard 15 20 "▼ 砂漠へ"  0xffe082
  ]
mapSigns MapOverworld =
  [ SignBoard 9  22 "灰鐘自由市"   0xf4c06c
  , SignBoard 19 5  "ミストリア"   0x81d8c3
  , SignBoard 45 17 "ガルヴァ"     0xf0806c
  , SignBoard 27 31 "ソラリス"     0xffe082
  , SignBoard 28 17 "七鐘聖域"     0x7ce6f0
  ]

-- Seamless Town <-> Overworld Warp Doors & Gates!
mapWarps :: MapId -> [WarpPoint]
mapWarps MapAshbell   = [WarpPoint 15 21 64 MapOverworld 10 26 "草原フィールドへ"]
mapWarps MapMistria   = [WarpPoint 15 21 64 MapOverworld 20 9  "翠霧の高原へ"]
mapWarps MapGalva     = [WarpPoint 15 21 64 MapOverworld 46 21 "鉄鎖の渓谷へ"]
mapWarps MapSolaris   = [WarpPoint 15 21 64 MapOverworld 28 35 "白砂の砂漠へ"]
mapWarps MapOverworld =
  [ WarpPoint 10 25 24 MapAshbell 15 19 "灰鐘自由市へ入る"
  , WarpPoint 20 8  24 MapMistria 15 19 "ミストリアへ入る"
  , WarpPoint 46 20 24 MapGalva   15 19 "ガルヴァへ入る"
  , WarpPoint 28 34 24 MapSolaris 15 19 "ソラリスへ入る"
  ]
