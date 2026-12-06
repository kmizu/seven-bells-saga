module Battle
  ( HeroId(..), Formation(..), WeaponKind(..), WeaponSlot(..), Move(..), Encounter(..), Battle
  , heroName, heroActorId, heroWeapons, weaponKindLabel, formationName, formationDesc, moveName
  , newBattle, tickBattle, outcome, learnedMoves, battleCue, isTargeting, renderBattle
  ) where

import Control.Monad (forM_, when)
import Data.Bits ((.&.))
import Data.List (nub)
import Draw (actor, actorAlpha, backdropAt, box, boxAlpha, foreground, label, portrait, vfx)

data HeroId = Ren | Mizuki | Celes | Gald | Lize | Kain | Fiona | Vargas
  deriving (Eq, Ord, Read, Show, Enum, Bounded)
data Formation = FerryLine | BelfryWall | ReverseSpear | AzureDragon deriving (Eq, Read, Show, Enum, Bounded)

data WeaponKind
  = WKBlade | WKDagger | WKMartial
  | WKClub  | WKAxe    | WKShield
  | WKStaff | WKWater  | WKLantern
  | WKSpear | WKGreat
  | WKBow   | WKSun
  deriving (Eq, Show)

data WeaponSlot = WeaponSlot
  { wsKind  :: WeaponKind
  , wsName  :: String
  , wsMoves :: [Move]      -- row 0 = base attack/spell, rows 1..N = techs
  } deriving (Eq, Show)

data Move
  -- Akari: Blade / Dagger / Martial
  = Cut | Surge | Gale | Dawn | Tempest
  | Feint | QuickStab | FinalLetter
  | Kick | CounterStance
  -- Nagi: Club / Axe / Shield
  | Tap | Break | Shock | BellCrush
  | Tomahawk | TimberCut | HighNabla
  | Guard | Parry
  -- Suzu: Water / Lantern / Staff
  | StaffHit | SpiritGift
  | Dew | Tide | Maelstrom
  | Heal | GrandHeal
  -- Genji: Spear / Greatsword
  | Thrust | Harpoon | Sweep | DragonSpear
  | HeavySlash | FlowCut | AshMoonFlower
  -- Leila: Bow / Sun Magic
  | BowShot | ShadowBind | ArrowRain | PhoenixArrow | MillionStars
  | SunRay | SolarWind | SunBless
  deriving (Eq, Ord, Read, Show)

data Encounter = Encounter
  { encScene  :: Int       -- 12..20 battle backdrop
  , encTitle  :: String
  , encBoss   :: Bool
  , encFoes   :: [Int]     -- 1..3 foe kinds (0..5)
  , encCrowns :: Int       -- Crown reward on victory
  } deriving (Eq, Show)

data HeroUnit = HeroUnit
  { hId     :: HeroId
  , hHP     :: Int
  , hMaxHP  :: Int
  , hBP     :: Int
  , hWeapon :: Int        -- selected weapon slot index
  , hMove   :: Move
  , hTarget :: Int
  , hLoss   :: Int
  , hHeal   :: Int
  } deriving (Eq, Show)

data FoeUnit = FoeUnit
  { fKind    :: Int       -- 0=wolf, 1=kestrel, 2=diver, 3=catfish, 4=ironcrab, 5=wisp
  , fHP      :: Int
  , fMaxHP   :: Int
  , fStunned :: Bool
  , fLoss    :: Int
  } deriving (Eq, Show)

data ActSlot = HeroAct Int | FoeAct Int deriving (Eq, Show)

data BPhase
  = ChooseCmd    Int Int Int      -- hero index, weapon slot index (←/→), row index (↑/↓; 0=weapon base)
  | ChooseTarget Int Int Int Int  -- hero index, weapon slot, row, target foe index
  | Perform [ActSlot] Int Int     -- remaining queue, current step index, frame tick
  | Victory Int
  | Won
  | Lost
  deriving (Eq, Show)

data Battle = Battle
  { bEnc       :: Encounter
  , bForm      :: Formation
  , bWepTier   :: Int           -- 0..3 town blacksmith upgrade tier
  , bTurn      :: Int
  , bPhase     :: BPhase
  , bHeroes    :: [HeroUnit]
  , bFoes      :: [FoeUnit]
  , bLearned   :: [Move]
  , bSparkNow  :: Maybe Move    -- newly sparked move on current action
  , bChainLen  :: Int           -- number of chained hero techs this turn (0, 2..4)
  , bChainStep :: Int           -- how many hero links have fired so far
  , bBroken    :: Bool          -- whether enemy heavy was broken this turn
  , bCue       :: Int           -- SFX cue emitted on this tick
  , bLastMsg   :: String
  } deriving (Eq, Show)

heroName :: HeroId -> String
heroName Ren    = "レン"
heroName Mizuki = "ミズキ"
heroName Celes  = "セレス"
heroName Gald   = "ガルド"
heroName Lize   = "リゼ"
heroName Kain   = "カイン"
heroName Fiona  = "フィオナ"
heroName Vargas = "バルガス"

heroActorId :: HeroId -> Int
heroActorId Ren    = 0
heroActorId Mizuki = 1
heroActorId Celes  = 2
heroActorId Gald   = 3
heroActorId Lize   = 4
heroActorId Kain   = 5
heroActorId Fiona  = 6
heroActorId Vargas = 7

weaponKindLabel :: WeaponKind -> String
weaponKindLabel WKBlade   = "剣"
weaponKindLabel WKDagger  = "小剣"
weaponKindLabel WKMartial = "体術"
weaponKindLabel WKClub    = "槌"
weaponKindLabel WKAxe     = "斧"
weaponKindLabel WKShield  = "盾"
weaponKindLabel WKStaff   = "杖"
weaponKindLabel WKWater   = "水術"
weaponKindLabel WKLantern = "灯術"
weaponKindLabel WKSpear   = "槍"
weaponKindLabel WKGreat   = "大剣"
weaponKindLabel WKBow     = "弓"
weaponKindLabel WKSun     = "太陽術"

heroWeapons :: HeroId -> [Move] -> [WeaponSlot]
heroWeapons Ren known =
  [ WeaponSlot WKBlade "蒼鋼の旅剣"
      ([Cut, Surge, Gale] ++ [Dawn | Dawn `elem` known] ++ [Tempest | Tempest `elem` known])
  , WeaponSlot WKDagger "銀星の短剣"
      ([Feint, QuickStab] ++ [FinalLetter | FinalLetter `elem` known])
  , WeaponSlot WKMartial "体術"
      [Kick, CounterStance, Guard]
  ]
heroWeapons Mizuki known =
  [ WeaponSlot WKWater "水の術"
      ([Dew, Tide] ++ [Maelstrom | Maelstrom `elem` known])
  , WeaponSlot WKLantern "灯の術"
      ([Guard, Heal] ++ [GrandHeal | GrandHeal `elem` known])
  , WeaponSlot WKStaff "星晶の灯杖"
      [StaffHit, SpiritGift]
  ]
heroWeapons Celes known =
  [ WeaponSlot WKBow "星詠みの長弓"
      ([BowShot, ShadowBind, ArrowRain] ++ [PhoenixArrow | PhoenixArrow `elem` known] ++ [MillionStars | MillionStars `elem` known])
  , WeaponSlot WKSun "太陽の術"
      ([SunRay, SolarWind] ++ [SunBless | SunBless `elem` known])
  , WeaponSlot WKDagger "護身の短刀"
      ([Feint, QuickStab] ++ [FinalLetter | FinalLetter `elem` known] ++ [Guard])
  ]
heroWeapons Gald known =
  [ WeaponSlot WKSpear "水門番の銛槍"
      ([Thrust, Harpoon, Sweep] ++ [DragonSpear | DragonSpear `elem` known])
  , WeaponSlot WKGreat "歴戦の大刀"
      ([HeavySlash, FlowCut] ++ [AshMoonFlower | AshMoonFlower `elem` known])
  , WeaponSlot WKShield "鉄鎖の盾"
      [Guard, Parry]
  ]
heroWeapons Lize known =
  [ WeaponSlot WKClub "鍛冶師の大槌"
      ([Tap, Break, Shock] ++ [BellCrush | BellCrush `elem` known])
  , WeaponSlot WKAxe "紅蓮の手斧"
      ([Tomahawk, TimberCut] ++ [HighNabla | HighNabla `elem` known])
  , WeaponSlot WKShield "鉄の構え"
      [Guard, Parry]
  ]
heroWeapons Kain known =
  [ WeaponSlot WKDagger "紫影の双短剣"
      ([Feint, QuickStab] ++ [FinalLetter | FinalLetter `elem` known])
  , WeaponSlot WKBlade "帝国式細剣"
      ([Cut, Surge, Gale] ++ [Dawn | Dawn `elem` known] ++ [Tempest | Tempest `elem` known])
  , WeaponSlot WKMartial "隠密体術"
      [Kick, CounterStance, Guard]
  ]
heroWeapons Fiona known =
  [ WeaponSlot WKWater "星霜の水術"
      ([Dew, Tide] ++ [Maelstrom | Maelstrom `elem` known])
  , WeaponSlot WKSun "星辰の太陽術"
      ([SunRay, SolarWind] ++ [SunBless | SunBless `elem` known])
  , WeaponSlot WKStaff "天文の魔導杖"
      [StaffHit, SpiritGift, Guard]
  ]
heroWeapons Vargas known =
  [ WeaponSlot WKAxe "海賊王の大斧"
      ([Tomahawk, TimberCut] ++ [HighNabla | HighNabla `elem` known])
  , WeaponSlot WKGreat "蒼海の大剣"
      ([HeavySlash, FlowCut] ++ [AshMoonFlower | AshMoonFlower `elem` known])
  , WeaponSlot WKSpear "捕鯨の剛槍"
      ([Thrust, Harpoon, Sweep] ++ [DragonSpear | DragonSpear `elem` known])
  ]

formationName :: Formation -> String
formationName FerryLine    = "フリーファイト"
formationName BelfryWall   = "インペリアルクロス"
formationName ReverseSpear = "スペキュレイション"
formationName AzureDragon  = "蒼龍の陣"

formationDesc :: Formation -> String
formationDesc FerryLine    = "均整の四陣。連携威力＋１５％。"
formationDesc BelfryWall   = "前衛の被ダメ－２５％・後衛の術と回復を強化。"
formationDesc ReverseSpear = "突撃の楔陣。全員の攻撃威力＋２０％。"
formationDesc AzureDragon  = "連携特化陣！ 初期WP＋１＆連携威力＋２５％。"

foeName :: Int -> String
foeName 0 = "灰狼"
foeName 1 = "鉄羽の怪鳥"
foeName 2 = "帝国重装審問官"
foeName 3 = "潮呑みの主"
foeName 4 = "帝国鉄衛機兵"
foeName _ = "星鐘の鎖霊"

foeMaxHP :: Int -> Int
foeMaxHP 0 = 92
foeMaxHP 1 = 118
foeMaxHP 2 = 580
foeMaxHP 3 = 260
foeMaxHP 4 = 320
foeMaxHP _ = 135

foeActorId :: Int -> Int
foeActorId k = 8 + max 0 (min 5 k)

heroBaseHP :: HeroId -> Int
heroBaseHP Ren    = 112
heroBaseHP Mizuki = 96
heroBaseHP Celes  = 94
heroBaseHP Gald   = 128
heroBaseHP Lize   = 118
heroBaseHP Kain   = 104
heroBaseHP Fiona  = 92
heroBaseHP Vargas = 132

newBattle :: Encounter -> [HeroId] -> Formation -> [Move] -> Int -> Int -> Battle
newBattle enc roster form known hpBonus wepTier =
  let party = if null roster then [Ren, Mizuki] else take 4 roster
      startBP = if form == AzureDragon then 3 else 2
      mkHero hid = let mx = heroBaseHP hid + hpBonus
                   in HeroUnit hid mx mx startBP 0 (defaultMove hid) 0 0 0
      mkFoe k = let mx = foeMaxHP k in FoeUnit k mx mx False 0
  in Battle enc form wepTier 1 (ChooseCmd 0 0 0) (map mkHero party) (map mkFoe (encFoes enc)) known Nothing 0 0 False 0 ""

defaultMove :: HeroId -> Move
defaultMove Ren    = Cut
defaultMove Mizuki = Dew
defaultMove Celes  = BowShot
defaultMove Gald   = Thrust
defaultMove Lize   = Tap
defaultMove Kain   = Feint
defaultMove Fiona  = Dew
defaultMove Vargas = Tomahawk

outcome :: Battle -> Int
outcome b = case bPhase b of
  Won  -> 1
  Lost -> 2
  _    -> 0

learnedMoves :: Battle -> [Move]
learnedMoves = bLearned

battleCue :: Battle -> Int
battleCue = bCue

isTargeting :: Battle -> Bool
isTargeting b = case bPhase b of
  ChooseTarget {} -> True
  _               -> False

moveCost :: Move -> Int
moveCost Cut           = 0
moveCost Feint         = 0
moveCost Kick          = 0
moveCost Tap           = 0
moveCost Tomahawk      = 0
moveCost StaffHit      = 0
moveCost Dew           = 0
moveCost Thrust        = 0
moveCost HeavySlash    = 0
moveCost BowShot       = 0
moveCost SunRay        = 0
moveCost Guard         = 0
moveCost Surge         = 2
moveCost Gale          = 2
moveCost QuickStab     = 2
moveCost CounterStance = 1
moveCost Break         = 2
moveCost Shock         = 2
moveCost TimberCut     = 2
moveCost Parry         = 1
moveCost SpiritGift    = 1
moveCost Heal          = 2
moveCost Tide          = 2
moveCost Harpoon       = 2
moveCost Sweep         = 2
moveCost FlowCut       = 2
moveCost ShadowBind    = 2
moveCost ArrowRain     = 2
moveCost SolarWind     = 2
moveCost Dawn          = 3
moveCost FinalLetter   = 3
moveCost GrandHeal     = 3
moveCost SunBless      = 3
moveCost Maelstrom     = 4
moveCost Tempest       = 4
moveCost BellCrush     = 4
moveCost HighNabla     = 4
moveCost DragonSpear   = 4
moveCost AshMoonFlower = 4
moveCost PhoenixArrow  = 4
moveCost MillionStars  = 4

moveName :: Move -> String
moveName Cut           = "舟渡り"
moveName Surge         = "逆潮斬り"
moveName Gale          = "水月薙ぎ"
moveName Dawn          = "夜明け一文字"
moveName Tempest       = "紅蓮連斬"
moveName Feint         = "フェイント"
moveName QuickStab     = "アクセル刺し"
moveName FinalLetter   = "ファイナルレター"
moveName Kick          = "河岸蹴り"
moveName CounterStance = "見切り構え"
moveName Tap           = "返し打ち"
moveName Break         = "杭砕き"
moveName Shock         = "震水打"
moveName BellCrush     = "鐘楼砕き"
moveName Tomahawk      = "トマホーク"
moveName TimberCut     = "大木断"
moveName HighNabla     = "高速ナブラ"
moveName Guard         = "受け構え"
moveName Parry         = "パリイ"
moveName StaffHit      = "杖打ち"
moveName SpiritGift    = "気力送り"
moveName Dew           = "水鏡の雫"
moveName Heal          = "灯火の癒し"
moveName Tide          = "蒼波の柱"
moveName Maelstrom     = "激流の渦"
moveName GrandHeal     = "満潮の恵み"
moveName Thrust        = "銛突き"
moveName Harpoon       = "鎖穿ち"
moveName Sweep         = "潮薙ぎ"
moveName DragonSpear   = "龍尾貫き"
moveName HeavySlash    = "強撃"
moveName FlowCut       = "流し斬り"
moveName AshMoonFlower = "灰潮月花"
moveName BowShot       = "星矢射ち"
moveName ShadowBind    = "影縫い"
moveName ArrowRain     = "星雨連射"
moveName PhoenixArrow  = "紅陽の矢"
moveName MillionStars  = "星辰乱射"
moveName SunRay        = "陽光の矢"
moveName SolarWind     = "太陽風"
moveName SunBless      = "太陽の恵み"

moveShort :: Move -> String
moveShort Break         = "砕"
moveShort BellCrush     = "鐘"
moveShort Shock         = "震"
moveShort TimberCut     = "断"
moveShort HighNabla     = "渦"
moveShort Surge         = "潮"
moveShort Dawn          = "暁"
moveShort Tempest       = "紅"
moveShort Gale          = "月"
moveShort QuickStab     = "閃"
moveShort FinalLetter   = "終"
moveShort Tide          = "波"
moveShort Maelstrom     = "流"
moveShort Harpoon       = "穿"
moveShort Sweep         = "薙"
moveShort DragonSpear   = "龍"
moveShort FlowCut       = "流"
moveShort AshMoonFlower = "花"
moveShort ShadowBind    = "影"
moveShort ArrowRain     = "雨"
moveShort PhoenixArrow  = "陽"
moveShort MillionStars  = "星"
moveShort SolarWind     = "烈"
moveShort _             = "撃"

moveTag :: Move -> String
moveTag m
  | isGuardMove m = "防御"
  | m == SpiritGift = "補助"
  | isHealMove m  = if m == GrandHeal then "全体回復" else "回復"
  | isAoE m       = "全体"
  | otherwise     = "単体"

moveDesc :: Move -> String
moveDesc Cut           = "剣の基本斬撃。気力＋１。"
moveDesc Surge         = "鋭い強斬。『夜明け一文字』を閃く機会！"
moveDesc Gale          = "敵全体を薙ぐ。『紅蓮連斬』を閃く機会！"
moveDesc Dawn          = "【剣奥義】鐘の音に重ねる渾身の一閃！"
moveDesc Tempest       = "【剣奥義】敵陣を断つ紅の全体連斬！"
moveDesc Feint         = "素早い牽制で敵の体勢を揺らす。気力＋１。"
moveDesc QuickStab     = "急所を貫く小剣技。『ファイナルレター』閃き！"
moveDesc FinalLetter   = "【小剣奥義】必殺の急所貫通。強打も崩す！"
moveDesc Kick          = "軽快な蹴り上げ。気力＋１。"
moveDesc CounterStance = "身構えて被ダメを大幅軽減し、気力＋１。"
moveDesc Tap           = "鐘槌の基本打撃。気力＋１。"
moveDesc Break         = "体勢を崩す。『鐘楼砕き』を閃く機会！"
moveDesc Shock         = "敵全体へ衝撃波を放つ。"
moveDesc BellCrush     = "【槌奥義】敵の強打予兆を叩き折る大打撃！"
moveDesc Tomahawk      = "手斧を投げつける。気力＋１。"
moveDesc TimberCut     = "渾身の斧撃。『高速ナブラ』を閃く機会！"
moveDesc HighNabla     = "【斧奥義】怒涛の連続斬撃で敵を粉砕！"
moveDesc Guard         = "被ダメ１/４に軽減し、気力＋２。"
moveDesc Parry         = "攻撃を受け流して被ダメをほぼ無効化！"
moveDesc StaffHit      = "灯杖で打つ。気力＋１。"
moveDesc SpiritGift    = "仲間全員の気力を＋１分け与える！"
moveDesc Dew           = "水術の基本攻撃。気力＋１。"
moveDesc Heal          = "傷ついた仲間を回復。『満潮の恵み』閃き！"
moveDesc Tide          = "敵全体に水柱を呼ぶ。『激流の渦』閃き！"
moveDesc Maelstrom     = "【水術奥義】大渦が敵全体を呑み込む！"
moveDesc GrandHeal     = "【灯術奥義】全員を大きく回復＋気力＋１！"
moveDesc Thrust        = "銛槍の基本突き。気力＋１。"
moveDesc Harpoon       = "装甲を貫く一突き。連携の要。"
moveDesc Sweep         = "敵全体を薙ぎ払う。『龍尾貫き』閃き！"
moveDesc DragonSpear   = "【槍奥義】蒼雷を纏う貫通の全体龍槍！"
moveDesc HeavySlash    = "大刀の重い一撃。WP＋１。"
moveDesc FlowCut       = "敵の勢いを削ぐ斬撃。『灰潮月花』閃き！"
moveDesc AshMoonFlower = "【大剣奥義】月と花を斬り裂く三段奥義！"
moveDesc BowShot       = "星弓の基本射撃。WP＋１。"
moveDesc ShadowBind    = "敵の影を射抜いて崩す。『紅陽の矢』閃き！"
moveDesc ArrowRain     = "空から矢の雨を降らす。『星辰乱射』閃き！"
moveDesc PhoenixArrow  = "【弓奥義】不死鳥の炎を纏う必殺の一矢！"
moveDesc MillionStars  = "【弓奥義】流星のごとき矢が敵全体を貫く！"
moveDesc SunRay        = "太陽術の基本光線。WP＋１。"
moveDesc SolarWind     = "灼熱の太陽風で敵全体を焼く。『太陽の恵み』閃き！"
moveDesc SunBless      = "【太陽奥義】全員を大きく回復＋WP＋１！"

isAoE :: Move -> Bool
isAoE m = m `elem` [Gale, Tempest, Shock, Tide, Maelstrom, Sweep, DragonSpear, ArrowRain, MillionStars, SolarWind]

isHealMove :: Move -> Bool
isHealMove m = m `elem` [Heal, GrandHeal, SunBless]

isGuardMove :: Move -> Bool
isGuardMove m = m `elem` [Guard, Parry, CounterStance]

isSupportMove :: Move -> Bool
isSupportMove m = isHealMove m || m == SpiritGift

isOffensive :: Move -> Bool
isOffensive m = not (isGuardMove m) && not (isSupportMove m)

sparkUpgrade :: Move -> Maybe Move
sparkUpgrade Surge      = Just Dawn
sparkUpgrade Gale       = Just Tempest
sparkUpgrade QuickStab  = Just FinalLetter
sparkUpgrade Break      = Just BellCrush
sparkUpgrade TimberCut  = Just HighNabla
sparkUpgrade Heal       = Just GrandHeal
sparkUpgrade Tide       = Just Maelstrom
sparkUpgrade Sweep      = Just DragonSpear
sparkUpgrade FlowCut    = Just AshMoonFlower
sparkUpgrade ShadowBind = Just PhoenixArrow
sparkUpgrade ArrowRain  = Just MillionStars
sparkUpgrade SolarWind  = Just SunBless
sparkUpgrade _          = Nothing

canStillSpark :: Move -> [Move] -> Bool
canStillSpark m known = case sparkUpgrade m of
  Just upg -> upg `notElem` known
  Nothing  -> False

heavyTurn :: Battle -> Bool
heavyTurn b = bTurn b `mod` 3 == 2

livingHeroIndices :: Battle -> [Int]
livingHeroIndices b = [i | (i, h) <- zip [0..] (bHeroes b), hHP h > 0]

livingFoeIndices :: Battle -> [Int]
livingFoeIndices b = [i | (i, f) <- zip [0..] (bFoes b), fHP f > 0]

nextLivingHero :: Int -> Battle -> Maybe Int
nextLivingHero from b = case [i | i <- livingHeroIndices b, i > from] of
  (x:_) -> Just x
  []    -> Nothing

prevLivingHero :: Int -> Battle -> Maybe Int
prevLivingHero from b = case reverse [i | i <- livingHeroIndices b, i < from] of
  (x:_) -> Just x
  []    -> Nothing

computeChainLen :: Battle -> Int
computeChainLen b =
  let n = length [h | h <- bHeroes b, hHP h > 0, isOffensive (hMove h)]
  in if n >= 2 then n else 0

chainName :: Battle -> String
chainName b =
  let ms = [hMove h | h <- bHeroes b, hHP h > 0, isOffensive (hMove h)]
      base = concatMap moveShort (take 4 ms)
  in show (length ms) ++ "連携『" ++ base ++ "陣』"

tickBattle :: Int -> Battle -> Battle
tickBattle keys old =
  let b = old { bCue = 0 }
  in case bPhase b of
    ChooseCmd    hi wIx rIx      -> tickChooseCmd keys hi wIx rIx b
    ChooseTarget hi wIx rIx tFoe -> tickChooseTarget keys hi wIx rIx tFoe b
    Perform queue stepIdx t      -> tickPerform queue stepIdx t b
    Victory t
      | t >= 84 || (t >= 18 && pressed 16) -> b { bPhase = Won }
      | otherwise -> b { bPhase = Victory (t + 1) }
    _ -> b
  where
    pressed m = keys .&. m /= 0

-- RS3 Style: ←/→ instantly switches weapon/spell category, ↑/↓ picks weapon base (row 0) or tech (rows 1..N)!
tickChooseCmd :: Int -> Int -> Int -> Int -> Battle -> Battle
tickChooseCmd keys hi wIx rIx b
  | pressed 32, Just prev <- prevLivingHero hi b =
      let prevW = hWeapon (bHeroes b !! prev)
      in b { bPhase = ChooseCmd prev prevW 0, bCue = 6 }
  | pressed 4 =
      let nw = (safeW - 1) `mod` wLen
          hs' = setAt hi (hero { hWeapon = nw }) (bHeroes b)
      in b { bHeroes = hs', bPhase = ChooseCmd hi nw 0, bCue = 6 }
  | pressed 8 =
      let nw = (safeW + 1) `mod` wLen
          hs' = setAt hi (hero { hWeapon = nw }) (bHeroes b)
      in b { bHeroes = hs', bPhase = ChooseCmd hi nw 0, bCue = 6 }
  | pressed 1 = b { bPhase = ChooseCmd hi safeW ((safeR - 1) `mod` tLen), bCue = 6 }
  | pressed 2 = b { bPhase = ChooseCmd hi safeW ((safeR + 1) `mod` tLen), bCue = 6 }
  | pressed 16 && moveCost chosen <= hBP hero =
      let defTgt = if hTarget hero `elem` liveFoes then hTarget hero else head (liveFoes ++ [0])
      in if length liveFoes > 1 && isOffensive chosen && not (isAoE chosen)
           then b { bPhase = ChooseTarget hi safeW safeR defTgt, bCue = 6 }
           else confirmHeroMove hi safeW chosen defTgt b
  | otherwise = b
  where
    pressed m = keys .&. m /= 0
    hero = bHeroes b !! hi
    ws = heroWeapons (hId hero) (bLearned b)
    wLen = max 1 (length ws)
    safeW = wIx `mod` wLen
    menu = wsMoves (ws !! safeW)
    tLen = max 1 (length menu)
    safeR = rIx `mod` tLen
    chosen = menu !! safeR
    liveFoes = livingFoeIndices b

tickChooseTarget :: Int -> Int -> Int -> Int -> Int -> Battle -> Battle
tickChooseTarget keys hi wIx rIx tFoe b
  | pressed 32 = b { bPhase = ChooseCmd hi wIx rIx, bCue = 6 }
  | pressed 1 || pressed 4 =
      let curPos = maybe 0 id (lookup tFoe (zip liveFoes [0..]))
          nxtTgt = liveFoes !! ((curPos - 1) `mod` max 1 (length liveFoes))
      in b { bPhase = ChooseTarget hi wIx rIx nxtTgt, bCue = 6 }
  | pressed 2 || pressed 8 =
      let curPos = maybe 0 id (lookup tFoe (zip liveFoes [0..]))
          nxtTgt = liveFoes !! ((curPos + 1) `mod` max 1 (length liveFoes))
      in b { bPhase = ChooseTarget hi wIx rIx nxtTgt, bCue = 6 }
  | pressed 16 = confirmHeroMove hi wIx chosen tFoe b
  | otherwise = b
  where
    pressed m = keys .&. m /= 0
    hero = bHeroes b !! hi
    ws = heroWeapons (hId hero) (bLearned b)
    menu = wsMoves (ws !! (wIx `mod` max 1 (length ws)))
    chosen = menu !! (rIx `mod` max 1 (length menu))
    liveFoes = livingFoeIndices b

confirmHeroMove :: Int -> Int -> Move -> Int -> Battle -> Battle
confirmHeroMove hi wIx chosen tgt b =
  let hero = bHeroes b !! hi
      hs' = setAt hi (hero { hWeapon = wIx, hMove = chosen, hTarget = tgt }) (bHeroes b)
      b1 = b { bHeroes = hs', bCue = 6 }
  in case nextLivingHero hi b1 of
       Just nxt -> b1 { bPhase = ChooseCmd nxt (hWeapon (bHeroes b1 !! nxt)) 0 }
       Nothing  -> startTurn b1

startTurn :: Battle -> Battle
startTurn b =
  let hOrder = [HeroAct i | i <- livingHeroIndices b]
      fOrder = [FoeAct i | i <- livingFoeIndices b]
      queue  = hOrder ++ fOrder
      cLen   = computeChainLen b
      b1 = b { bChainLen = cLen
             , bChainStep = 0
             , bBroken = False
             , bSparkNow = Nothing
             , bFoes = map (\f -> f { fStunned = False, fLoss = 0 }) (bFoes b)
             , bHeroes = map (\h -> h { hLoss = 0, hHeal = 0 }) (bHeroes b)
             }
  in prepareSlot queue 0 b1

prepareSlot :: [ActSlot] -> Int -> Battle -> Battle
prepareSlot queue idx b
  | null (livingFoeIndices b)  = b { bPhase = Victory 0, bCue = 5, bSparkNow = Nothing }
  | null (livingHeroIndices b) = b { bPhase = Lost, bSparkNow = Nothing }
  | idx >= length queue =
      let firstH = head (livingHeroIndices b)
          firstW = hWeapon (bHeroes b !! firstH)
          resetH h = h { hMove = Guard, hLoss = 0, hHeal = 0 }
      in b { bPhase = ChooseCmd firstH firstW 0
           , bTurn = bTurn b + 1
           , bHeroes = map resetH (bHeroes b)
           , bSparkNow = Nothing
           , bChainLen = 0
           , bChainStep = 0
           , bBroken = False
           }
  | otherwise = case queue !! idx of
      HeroAct hi ->
        let h = bHeroes b !! hi
        in if hHP h <= 0
             then prepareSlot queue (idx + 1) b
             else
               let canSpark = case sparkUpgrade (hMove h) of
                     Just upg | upg `notElem` bLearned b ->
                       (bChainLen b >= 2 || encBoss (bEnc b) || bTurn b >= 2)
                     _ -> False
                   sp = if canSpark then sparkUpgrade (hMove h) else Nothing
                   nextStep = if isOffensive (hMove h) && bChainLen b >= 2
                                then bChainStep b + 1 else bChainStep b
               in b { bPhase = Perform queue idx 0
                    , bSparkNow = sp
                    , bChainStep = nextStep
                    }
      FoeAct fi ->
        let f = bFoes b !! fi
        in if fHP f <= 0
             then prepareSlot queue (idx + 1) b
             else b { bPhase = Perform queue idx 0, bSparkNow = Nothing }

slotDuration :: Battle -> Int
slotDuration b = case bSparkNow b of
  Just _  -> 66
  Nothing -> if bChainLen b >= 2 && bChainStep b >= 2 then 44 else 38

impactFrame :: Battle -> Int
impactFrame b = case bSparkNow b of
  Just _  -> 28
  Nothing -> 14

tickPerform :: [ActSlot] -> Int -> Int -> Battle -> Battle
tickPerform queue idx t b =
  let slot = queue !! idx
      impT = impactFrame b
      dur  = slotDuration b
  in if t == 6 && bSparkNow b /= Nothing
       then b { bPhase = Perform queue idx (t + 1), bCue = 3 }
     else if t == 4 && bChainLen b >= 2 && bChainStep b == 2 && isHeroSlot slot
       then b { bPhase = Perform queue idx (t + 1), bCue = 8 }
     else if t == impT
       then let b' = applyImpact slot b
            in b' { bPhase = Perform queue idx (t + 1) }
     else if t < dur
       then b { bPhase = Perform queue idx (t + 1) }
     else prepareSlot queue (idx + 1) b
  where
    isHeroSlot (HeroAct _) = True
    isHeroSlot _           = False

effectiveMove :: HeroUnit -> Battle -> Move
effectiveMove h b = case bSparkNow b of
  Just upg -> upg
  Nothing  -> hMove h

rechargeBP :: Int -> Move -> Int
rechargeBP bp Guard         = min 6 (bp + 2)
rechargeBP bp CounterStance = min 6 (bp + 1)
rechargeBP bp m
  | moveCost m == 0 = min 6 (bp + 1)
  | otherwise       = max 0 (bp - moveCost m)

baseDamage :: Move -> Int
baseDamage Cut           = 16
baseDamage Surge         = 34
baseDamage Gale          = 24
baseDamage Dawn          = 64
baseDamage Tempest       = 52
baseDamage Feint         = 14
baseDamage QuickStab     = 32
baseDamage FinalLetter   = 66
baseDamage Kick          = 17
baseDamage Tap           = 15
baseDamage Break         = 28
baseDamage Shock         = 22
baseDamage BellCrush     = 68
baseDamage Tomahawk      = 16
baseDamage TimberCut     = 36
baseDamage HighNabla     = 70
baseDamage StaffHit      = 13
baseDamage Dew           = 15
baseDamage Tide          = 26
baseDamage Maelstrom     = 54
baseDamage Thrust        = 17
baseDamage Harpoon       = 33
baseDamage Sweep         = 25
baseDamage DragonSpear   = 56
baseDamage HeavySlash    = 19
baseDamage FlowCut       = 34
baseDamage AshMoonFlower = 72
baseDamage BowShot       = 17
baseDamage ShadowBind    = 30
baseDamage ArrowRain     = 26
baseDamage PhoenixArrow  = 68
baseDamage MillionStars  = 58
baseDamage SunRay        = 16
baseDamage SolarWind     = 28
baseDamage _             = 0

applyImpact :: ActSlot -> Battle -> Battle
applyImpact (HeroAct hi) b =
  let h = bHeroes b !! hi
      m = effectiveMove h b
      newBP = rechargeBP (hBP h) (hMove h)
      learned' = case bSparkNow b of
        Just upg -> nub (upg : bLearned b)
        Nothing  -> bLearned b
  in if isGuardMove m then
       let hs' = setAt hi (h { hBP = newBP }) (bHeroes b)
           txt = case m of
             Parry         -> heroName (hId h) ++ "は受け流しの構えをとった！"
             CounterStance -> heroName (hId h) ++ "は敵の動きを見切り、気力を整えた！"
             _             -> heroName (hId h) ++ "は防御を固め、気力を蓄えた。"
       in b { bHeroes = hs', bCue = 9, bLastMsg = txt }
     else if m == SpiritGift then
       let hs1 = setAt hi (h { hBP = newBP }) (bHeroes b)
           hs' = map (\u -> if hHP u > 0 then u { hBP = min 6 (hBP u + 1), hHeal = 0 } else u) hs1
       in b { bHeroes = hs', bCue = 7, bLastMsg = "灯杖の輝きが仲間全員の気力を高めた！" }
     else if isHealMove m then
       let bonus = if bForm b == BelfryWall then 12 else 0
           isAllHeal = m `elem` [GrandHeal, SunBless]
           amt = (if isAllHeal then 54 else 48) + bonus
           hs1 = setAt hi (h { hBP = newBP }) (bHeroes b)
           hs' = if isAllHeal
                   then map (\u -> if hHP u > 0
                                     then let nh = min (hMaxHP u) (hHP u + amt)
                                          in u { hHP = nh, hBP = min 6 (hBP u + 1), hHeal = nh - hHP u }
                                     else u) hs1
                   else
                     let live = [(i, x) | (i, x) <- zip [0..] hs1, hHP x > 0]
                         worstI = fst $ foldl1 (\a c -> if hHP (snd c) * hMaxHP (snd a) < hHP (snd a) * hMaxHP (snd c) then c else a) live
                         tgtU = hs1 !! worstI
                         nh = min (hMaxHP tgtU) (hHP tgtU + amt)
                     in setAt worstI (tgtU { hHP = nh, hHeal = nh - hHP tgtU }) hs1
       in b { bHeroes = hs', bLearned = learned', bCue = 7
            , bLastMsg = if m == SunBless then "太陽の慈光が仲間全員を癒やし、WPを高めた！"
                         else if m == GrandHeal then "満潮の光が仲間全員を包み込んだ！"
                         else "柔らかな灯火が傷を癒やした！" }
     else
       let formMul = if bForm b == ReverseSpear then 120 else 100
           wepMul  = 100 + bWepTier b * 18
           chainMul = case bChainLen b of
             2 -> if bForm b `elem` [FerryLine, AzureDragon] then 140 else 125
             3 -> if bForm b == AzureDragon then 170 else if bForm b == FerryLine then 160 else 145
             4 -> if bForm b == AzureDragon then 200 else if bForm b == FerryLine then 190 else 170
             5 -> if bForm b == AzureDragon then 235 else 210
             _ -> 100
           dmg = (((baseDamage m * wepMul `div` 100) * formMul `div` 100) * chainMul) `div` 100
           liveF = livingFoeIndices b
           tgtF = if hTarget h `elem` liveF then hTarget h else head (liveF ++ [0])
           hitIndices = if isAoE m then liveF else [tgtF]
           breaksHeavy = heavyTurn b && (bChainLen b >= 2 || m `elem` [BellCrush, FinalLetter, Feint, ShadowBind, PhoenixArrow])
           hitFoe (fi, f)
             | fi `elem` hitIndices && fHP f > 0 =
                 let nh = max 0 (fHP f - dmg)
                 in f { fHP = nh, fLoss = fHP f - nh, fStunned = fStunned f || breaksHeavy }
             | otherwise = f { fLoss = 0 }
           fs' = map hitFoe (zip [0..] (bFoes b))
           hs' = setAt hi (h { hBP = newBP }) (bHeroes b)
           cue = case hId h of
             Lize   -> 1
             Vargas -> 1
             Mizuki -> 7
             Fiona  -> 7
             _      -> 2
           msg = case bSparkNow b of
             Just upg -> "閃き！『" ++ moveName upg ++ "』を会得！ " ++ show dmg ++ " のダメージ！"
             Nothing
               | breaksHeavy -> "連携が敵の強打を崩した！ BREAK！ " ++ show dmg ++ " のダメージ！"
               | isAoE m     -> "敵全体に " ++ show dmg ++ " のダメージ！"
               | otherwise   -> show dmg ++ " のダメージ！"
       in b { bHeroes = hs', bFoes = fs', bLearned = learned'
            , bBroken = bBroken b || breaksHeavy, bCue = cue, bLastMsg = msg }

applyImpact (FoeAct fi) b =
  let f = bFoes b !! fi
  in if fStunned f && heavyTurn b then
       b { bCue = 9, bLastMsg = foeName (fKind f) ++ "は崩され、強打を放てない！" }
     else
       let raw = foeAttackPower (fKind f) (heavyTurn b)
           liveH = livingHeroIndices b
           isAll = heavyTurn b
           targetIdx =
             if bForm b == BelfryWall && any (\i -> hId (bHeroes b !! i) `elem` [Gald, Lize, Vargas]) liveH
               then head [i | i <- liveH, hId (bHeroes b !! i) `elem` [Gald, Lize, Vargas]]
               else liveH !! ((bTurn b + fi) `mod` max 1 (length liveH))
           hitOne (hi, h)
             | hHP h <= 0 = h { hLoss = 0 }
             | isAll || hi == targetIdx =
                 let wallRed = if bForm b == BelfryWall && hId h `elem` [Gald, Lize, Vargas] then 75 else 100
                     dmg1 = max 1 (raw * wallRed `div` 100)
                     finalD = case hMove h of
                       Parry         -> max 1 (dmg1 `div` 8)
                       CounterStance -> max 1 (dmg1 `div` 4)
                       Guard         -> max 1 (dmg1 `div` 4)
                       _             -> dmg1
                     nh = max 0 (hHP h - finalD)
                 in h { hHP = nh, hLoss = hHP h - nh }
             | otherwise = h { hLoss = 0 }
           hs' = map hitOne (zip [0..] (bHeroes b))
       in b { bHeroes = hs', bCue = 4
            , bLastMsg = foeName (fKind f) ++ "の" ++ foeMoveName (fKind f) (heavyTurn b) ++ "！" }

foeAttackPower :: Int -> Bool -> Int
foeAttackPower 0 True  = 28
foeAttackPower 0 False = 14
foeAttackPower 1 True  = 34
foeAttackPower 1 False = 17
foeAttackPower 2 True  = 52
foeAttackPower 2 False = 26
foeAttackPower 3 True  = 40
foeAttackPower 3 False = 20
foeAttackPower 4 True  = 44
foeAttackPower 4 False = 22
foeAttackPower _ True  = 32
foeAttackPower _ False = 16

foeMoveName :: Int -> Bool -> String
foeMoveName 0 True  = "牙嵐"
foeMoveName 0 False = "噛みつき"
foeMoveName 1 True  = "鉄羽の雨"
foeMoveName 1 False = "嘴突き"
foeMoveName 2 True  = "落鐘・大濁流"
foeMoveName 2 False = "鐘楼打ち"
foeMoveName 3 True  = "霧呑みの大波"
foeMoveName 3 False = "大髭払い"
foeMoveName 4 True  = "鉄鎖圧砕"
foeMoveName 4 False = "大鋏撃"
foeMoveName _ True  = "怨鐘の残響"
foeMoveName _ False = "鎖打ち"

setAt :: Int -> a -> [a] -> [a]
setAt i v xs = take i xs ++ [v] ++ drop (i + 1) xs

-- ============================================================================
-- RENDERING: Authentic Romancing SaGa 2 / 3 Full-Screen Side-View Battle
-- ============================================================================

ink, slate, ivory, gold, teal, muted, red, cyan :: Int
ink     = 0x101c28
slate   = 0x243848
ivory   = 0xfff1cf
gold    = 0xffca69
teal    = 0x66dac9
muted   = 0x9cb5bc
red     = 0xf07864
cyan    = 0x7ce6f0

-- 5-Hero Romancing SaGa Formations!
heroSlotPos :: Formation -> Int -> Int -> (Int, Int)
heroSlotPos form total i =
  let positions = case form of
        FerryLine    -> [(255, 290), (315, 345), (215, 365), (275, 425), (155, 405)]
        BelfryWall   -> [(335, 355), (265, 295), (265, 415), (185, 315), (185, 400)]
        ReverseSpear -> [(340, 355), (275, 305), (275, 405), (200, 325), (200, 388)]
        AzureDragon  -> [(315, 285), (280, 325), (245, 365), (210, 405), (175, 440)]
  in if total == 2
       then [(235, 328), (305, 405)] !! (i `mod` 2)
       else positions !! (i `mod` 5)

foeSlotPos :: Int -> Int -> (Int, Int)
foeSlotPos 1 _ = (700, 378)
foeSlotPos 2 0 = (655, 330)
foeSlotPos 2 _ = (745, 408)
foeSlotPos _ 0 = (645, 318)
foeSlotPos _ 1 = (740, 372)
foeSlotPos _ _ = (670, 424)

-- Classic Romancing SaGa 3 translucent blue-black window with crisp thick white border!
rs3Window :: Int -> Int -> Int -> Int -> Int -> IO ()
rs3Window x y w h borderCol = do
  boxAlpha x y w h 0x0b2236 168
  box (x - 3) (y - 3) (w + 6) 3 borderCol
  box (x - 3) (y + h) (w + 6) 3 borderCol
  box (x - 3) y 3 h borderCol
  box (x + w) y 3 h borderCol
  -- Inner 1px dark bevel for authentic SFC RS3 crispness
  box x y w 1 0x08131d
  box x (y + h - 1) w 1 0x08131d

renderBattle :: Battle -> Int -> IO ()
renderBattle b frame = do
  let (shakeX, shakeY) = case bPhase b of
        Perform _ _ t
          | t >= impactFrame b && t <= impactFrame b + 8 ->
              let mag = if bSparkNow b /= Nothing || bChainLen b >= 2 then 9 else 5
              in (if even t then mag else -mag, if odd (t `div` 2) then mag `div` 2 else -(mag `div` 2))
        _ -> (0, 0)
  backdropAt (encScene (bEnc b)) frame (480 + shakeX * 2) (340 + shakeY * 2)
  combatStage b frame shakeX shakeY
  foreground (encScene (bEnc b)) frame 480 340
  case bPhase b of
    Perform _ _ t | t == impactFrame b || t == impactFrame b + 1 ->
      boxAlpha 0 0 960 540 (if bSparkNow b /= Nothing then 0xffefb0 else 0xffffff) 55
    _ -> pure ()
  case bPhase b of
    ChooseCmd hi wIx rIx         -> rs3CommandOverlay b hi wIx rIx frame
    ChooseTarget hi _ _ tFoe     -> rs3TargetOverlay b hi tFoe frame
    Perform queue idx t          -> topActionPlate b (queue !! idx) t
    Victory _                    -> rsResultBanner ("戦いに勝利！  " ++ show (encCrowns (bEnc b)) ++ " クラウン獲得！") "戦 闘 勝 利"
    Won                          -> rsResultBanner ("戦いに勝利！  " ++ show (encCrowns (bEnc b)) ++ " クラウン獲得！") "戦 闘 勝 利"
    Lost                         -> rsResultBanner "鐘の音が遠のく……" "全 滅"

-- Authentic Romancing SaGa 3 Battle Command UI:
-- [Hero Name] (top-left)   [WP X/6] (top-right)
-- [ Translucent Weapon-Top & Tech List Window ] (left) with pointing hand cursor & cyan highlight!
rs3CommandOverlay :: Battle -> Int -> Int -> Int -> Int -> IO ()
rs3CommandOverlay b hi wIx rIx frame = do
  let h = bHeroes b !! hi
      ws = heroWeapons (hId h) (bLearned b)
      safeW = wIx `mod` max 1 (length ws)
      curSlot = ws !! safeW
      techs = wsMoves curSlot
      safeR = rIx `mod` max 1 (length techs)
      selected = techs !! safeR
      short = moveCost selected > hBP h
      -- 1. Top-Left Character Name Box (like [ ハリード ])
      nx = 58; ny = 16; nw = 248; nh = 40
  rs3Window nx ny nw nh 0xeef5fa
  label (nx + 14) (ny + 7) 22 ivory (heroName (hId h))
  label (nx + 114) (ny + 11) 16 (if hHP h * 4 <= hMaxHP h then red else teal)
    ("HP " ++ show (hHP h) ++ "/" ++ show (hMaxHP h))

  -- 2. Top-Right WP / 技P Box (like [ WP  0 / 28 ])
  let wx = 700; wy = 16; ww = 212; wh = 40
  rs3Window wx wy ww wh 0xeef5fa
  label (wx + 16) (wy + 11) 16 gold "WP"
  label (wx + 66) (wy + 8) 21 ivory (show (hBP h) ++ " / 6")
  when (heavyTurn b) $ do
    rs3Window 384 16 252 40 red
    label 400 26 16 gold "⚠ 敵が強打を溜めている！"

  -- 3. Main Translucent Weapon & Tech Window (directly below Character Name Box!)
  --    Row 0 = Weapon / Spell Category Name (← → switches weapon!)
  --    Rows 1..N = Techniques usable with this weapon!
  let lx = 58; ly = 70; lw = 316
      rowH = 34
      lh = max 4 (length techs) * rowH + 14
  rs3Window lx ly lw lh 0xeef5fa
  forM_ (zip [0..] techs) $ \(i, m) -> do
    let ry = ly + 7 + i * rowH
        sel = i == safeR
        canAfford = moveCost m <= hBP h
        isTop = i == 0
        rowLabel = if isTop
                     then wsName curSlot ++ (if bWepTier b > 0 && wsKind curSlot `notElem` [WKWater, WKLantern, WKSun, WKShield, WKMartial]
                                               then " +" ++ show (bWepTier b) else "")
                     else moveName m
        sparkMark = if canStillSpark m (bLearned b) then "✦" else ""
        txtCol | not canAfford = muted
               | sel           = 0xffffff
               | isTop         = gold
               | otherwise     = ivory
    -- Iconic RS3 bright teal-cyan selection bar!
    when sel $ do
      boxAlpha (lx + 3) ry (lw - 6) (rowH - 2) 0x2094a8 215
      -- Pointing hand cursor outside the left border (like RS3!)
      let bob = (frame `div` 8) `mod` 3
      label (lx - 34 + bob) (ry + 3) 24 0xffffff "☞"
    -- Row text (weapon name on row 0, tech names on rows 1..N)
    label (lx + 14) (ry + 5) 20 txtCol (sparkMark ++ rowLabel)
    -- Right side: ◀ ▶ hint on Row 0 (weapon switch), or WP cost on Rows 1..N
    if isTop
      then label (lx + lw - 62) (ry + 8) 14 (if sel then 0xffffff else cyan) "◀  ▶"
      else do
        let cTxt = if moveCost m == 0 then "0" else show (moveCost m)
        label (lx + lw - 38) (ry + 8) 16 (if canAfford then (if sel then 0xffffff else gold) else red) cTxt

  -- 4. Subtle translucent 1-line move description & key guide at the very bottom
  boxAlpha 24 494 912 34 0x0a1c2c 180
  box 24 494 912 1 slate
  label 38 502 15 (if short then red else ivory)
    ((if safeR == 0 then "[" ++ weaponKindLabel (wsKind curSlot) ++ "・通常] " else "【" ++ moveTag selected ++ "】 ")
     ++ (if short then "WP不足！ " else "") ++ moveDesc selected)
  label 662 503 13 muted "←→ 武器切替  ↑↓ 技  Z 決定  X 戻る"

-- Target Selection Overlay (when choosing among multiple enemies)
rs3TargetOverlay :: Battle -> Int -> Int -> Int -> IO ()
rs3TargetOverlay b hi tFoe frame = do
  let f = bFoes b !! (tFoe `mod` max 1 (length (bFoes b)))
      (fx, fy) = foeSlotPos (length (bFoes b)) tFoe
      bob = (frame `div` 6) `mod` 4
  rs3Window 58 16 280 40 0xeef5fa
  label 74 24 20 ivory (foeName (fKind f))
  rs3Window 700 16 212 40 0xeef5fa
  label 716 26 16 gold (heroName (hId (bHeroes b !! hi)) ++ "：対象選択")
  -- Pointing hand cursor right beside the targeted enemy!
  label (fx - 86 + bob) (fy - 62) 28 0xffffff "☞"
  boxAlpha 24 494 912 34 0x0a1c2c 180
  label 38 502 15 ivory "攻撃する敵を選んでください（↑↓←→ 対象切替   Z 決定   X 戻る）"

-- Iconic Romancing SaGa 2 / 3 Top-Center Technique Name Banner during Action Playback!
topActionPlate :: Battle -> ActSlot -> Int -> IO ()
topActionPlate b slot t = do
  let (title, sub, borderCol) = case slot of
        HeroAct hi ->
          let h = bHeroes b !! hi
              m = effectiveMove h b
          in case bSparkNow b of
               Just upg -> ("✦ 閃き！  " ++ moveName upg ++ " ✦", heroName (hId h) ++ "が新技を会得！", gold)
               Nothing
                 | bChainLen b >= 2 && isOffensive m ->
                     (chainName b ++ "  —  " ++ moveName m, heroName (hId h) ++ " (" ++ show (bChainStep b) ++ "/" ++ show (bChainLen b) ++ "連携)", gold)
                 | otherwise -> (moveName m, heroName (hId h), 0xeef5fa)
        FoeAct fi ->
          let f = bFoes b !! fi
          in (foeMoveName (fKind f) (heavyTurn b), foeName (fKind f), red)
  rs3Window 230 16 500 54 borderCol
  label 252 22 22 (if borderCol == gold then gold else ivory) title
  label 252 47 13 muted (if t < impactFrame b then sub else bLastMsg b)
  case slot of
    HeroAct hi | bSparkNow b /= Nothing ->
      portrait (heroActorId (hId (bHeroes b !! hi))) 16 20 164 235 False
    _ -> pure ()

rsResultBanner :: String -> String -> IO ()
rsResultBanner msg title = do
  rs3Window 230 176 500 148 gold
  label 266 196 18 gold title
  label 264 230 34 ivory msg
  label 266 286 15 muted "Z / Enter   次へ進む"

-- ============================================================================
-- PER-TECHNIQUE CHOREOGRAPHY: Unique Motion, Trajectory, Afterimages, & VFX!
-- ============================================================================

data MotionStyle
  = MStepSlash       -- Crisp step-in & cleave (Cut, HeavySlash, TimberCut, Tap)
  | MDashThrough     -- Blinding pass-through past enemy + zanshin (Dawn, FinalLetter, DragonSpear, FlowCut)
  | MHighLeap        -- Soaring parabolic leap slam (Break, BellCrush, Kick)
  | MFlurryOrbit     -- Multi-hit zig-zag / orbiting rush (Tempest, HighNabla, AshMoonFlower)
  | MFeintDart       -- Dart forward -> back-hop fakeout -> rapid stab (Feint)
  | MBlinkThrust     -- Instantaneous blink-dash pierce (QuickStab, Thrust, Harpoon)
  | MSweepCenter     -- Glide into enemy formation center for wide sweep (Gale, Sweep, Surge)
  | MGroundSlam      -- Stay in front rank & slam ground to send shockwaves (Shock)
  | MThrownWeapon    -- Stay in place & hurl spinning projectile (Tomahawk)
  | MLevitateCast    -- Hover / raise staff in radiant casting pose (Dew, Tide, Maelstrom, Heal, GrandHeal, SpiritGift)
  | MHopBonk         -- Energetic little hop-dash bonk (StaffHit)
  | MGuardBrace      -- Defend / Parry / Counter stance
  deriving (Eq, Show)

moveMotion :: Move -> MotionStyle
moveMotion Cut           = MStepSlash
moveMotion Surge         = MSweepCenter
moveMotion Gale          = MSweepCenter
moveMotion Dawn          = MDashThrough
moveMotion Tempest       = MFlurryOrbit
moveMotion Feint         = MFeintDart
moveMotion QuickStab     = MBlinkThrust
moveMotion FinalLetter   = MDashThrough
moveMotion Kick          = MHighLeap
moveMotion CounterStance = MGuardBrace
moveMotion Tap           = MStepSlash
moveMotion Break         = MHighLeap
moveMotion Shock         = MGroundSlam
moveMotion BellCrush     = MHighLeap
moveMotion Tomahawk      = MThrownWeapon
moveMotion TimberCut     = MStepSlash
moveMotion HighNabla     = MFlurryOrbit
moveMotion Guard         = MGuardBrace
moveMotion Parry         = MGuardBrace
moveMotion StaffHit      = MHopBonk
moveMotion SpiritGift    = MLevitateCast
moveMotion Dew           = MLevitateCast
moveMotion Heal          = MLevitateCast
moveMotion Tide          = MLevitateCast
moveMotion Maelstrom     = MLevitateCast
moveMotion GrandHeal     = MLevitateCast
moveMotion Thrust        = MBlinkThrust
moveMotion Harpoon       = MBlinkThrust
moveMotion Sweep         = MSweepCenter
moveMotion DragonSpear   = MDashThrough
moveMotion HeavySlash    = MStepSlash
moveMotion FlowCut       = MDashThrough
moveMotion AshMoonFlower = MFlurryOrbit
moveMotion BowShot       = MThrownWeapon
moveMotion ShadowBind    = MThrownWeapon
moveMotion ArrowRain     = MGroundSlam
moveMotion PhoenixArrow  = MThrownWeapon
moveMotion MillionStars  = MGroundSlam
moveMotion SunRay        = MLevitateCast
moveMotion SolarWind     = MLevitateCast
moveMotion SunBless      = MLevitateCast

-- Dedicated (vfxKind, primaryColor, size) for every single technique!
moveVfx :: Move -> (Int, Int, Int)
moveVfx Cut           = (1,  0xf28068, 56)
moveVfx Surge         = (1,  0x66e8d5, 76)
moveVfx Gale          = (1,  0x9ce8ff, 78)
moveVfx Dawn          = (10, 0xffd86b, 230)
moveVfx Tempest       = (9,  0xf0564a, 82)
moveVfx Feint         = (4,  0x8ce8f5, 95)
moveVfx QuickStab     = (4,  0x7ce6f0, 145)
moveVfx FinalLetter   = (13, 0xff5a6e, 95)
moveVfx Kick          = (2,  0xf5a858, 58)
moveVfx Tap           = (2,  0xf4c06c, 52)
moveVfx Break         = (15, 0xf4c06c, 96)
moveVfx Shock         = (15, 0x66dac9, 102)
moveVfx BellCrush     = (15, 0xffd86b, 138)
moveVfx Tomahawk      = (2,  0xe86b58, 62)
moveVfx TimberCut     = (1,  0xff7a4d, 86)
moveVfx HighNabla     = (12, 0xf25c54, 84)
moveVfx StaffHit      = (2,  0xffe082, 46)
moveVfx Dew           = (3,  0x66e8f5, 36)
moveVfx Tide          = (3,  0x4ec4e8, 52)
moveVfx Maelstrom     = (14, 0x4ec4e8, 96)
moveVfx Thrust        = (4,  0x9ce8ff, 125)
moveVfx Harpoon       = (4,  0xffca69, 165)
moveVfx Sweep         = (1,  0x7aaee8, 86)
moveVfx DragonSpear   = (16, 0x7ce6f0, 220)
moveVfx HeavySlash    = (1,  0xb88ce8, 84)
moveVfx FlowCut       = (1,  0x7ce6f0, 82)
moveVfx AshMoonFlower = (9,  0xe8b8ff, 92)
moveVfx BowShot       = (17, 0xffd86b, 55)
moveVfx ShadowBind    = (17, 0xb88ce8, 65)
moveVfx ArrowRain     = (17, 0xffe082, 95)
moveVfx PhoenixArrow  = (18, 0xff6b48, 88)
moveVfx MillionStars  = (17, 0xffd86b, 115)
moveVfx SunRay        = (18, 0xffe082, 54)
moveVfx SolarWind     = (18, 0xff9d42, 86)
moveVfx _             = (3,  0xffe082, 40)

-- Compute exact (dx, dy, poseOverride, afterimageCount) for a hero's unique move motion!
computeMotion :: MotionStyle -> Int -> Int -> Int -> (Int, Int, Int, Int)
computeMotion style distX distY tEff = case style of
  MStepSlash ->
    let f = ramp tEff 5 13 22 36
    in ((distX * f) `div` 100, (distY * f) `div` 100, 2, if tEff >= 7 && tEff <= 14 then 1 else 0)
  MDashThrough ->
    let pastX = distX + 115
        f | tEff < 7  = -(tEff * 4)
          | tEff < 14 = (pastX * (tEff - 7)) `div` 7
          | tEff <= 24 = pastX
          | otherwise = (pastX * max 0 (37 - tEff)) `div` 13
        fy | tEff < 7 = 0
           | tEff <= 24 = (distY * min 7 (tEff - 7)) `div` 7
           | otherwise = (distY * max 0 (37 - tEff)) `div` 13
    in (f, fy, if tEff >= 15 && tEff <= 24 then 7 else 2, if tEff >= 7 && tEff <= 17 then 4 else 0)
  MHighLeap ->
    let f = ramp tEff 5 14 23 36
        leap = if tEff >= 5 && tEff <= 16
                 then let u = tEff - 5 in -(u * (11 - u)) * 4
                 else 0
    in ((distX * f) `div` 100, (distY * f) `div` 100 + leap, 2, if tEff >= 6 && tEff <= 15 then 3 else 0)
  MFlurryOrbit ->
    let f = ramp tEff 4 11 26 36
        zigX = if tEff >= 11 && tEff <= 25 then (if (tEff `div` 3) `mod` 2 == 0 then 58 else -26) else 0
        zigY = if tEff >= 11 && tEff <= 25 then (if (tEff `div` 2) `mod` 2 == 0 then -34 else 14) else 0
    in ((distX * f) `div` 100 + zigX, (distY * f) `div` 100 + zigY, 2, if tEff >= 7 && tEff <= 25 then 4 else 0)
  MFeintDart ->
    let x | tEff < 5  = (distX * tEff) `div` 10
          | tEff < 9  = (distX * (9 - tEff)) `div` 12
          | tEff < 14 = (distX * (tEff - 8)) `div` 6
          | tEff <= 21 = distX
          | otherwise = (distX * max 0 (36 - tEff)) `div` 15
        y = (distY * min 100 (max 0 (x * 100 `div` max 1 (abs distX)))) `div` 100
    in (x, y, 2, if tEff >= 9 && tEff <= 15 then 2 else 0)
  MBlinkThrust ->
    let f | tEff < 8  = -(tEff * 3)
          | tEff < 12 = (distX * (tEff - 8)) `div` 4
          | tEff <= 22 = distX
          | otherwise = (distX * max 0 (36 - tEff)) `div` 14
        fy = (distY * ramp tEff 8 12 22 36) `div` 100
    in (f, fy, 2, if tEff >= 8 && tEff <= 15 then 3 else 0)
  MSweepCenter ->
    let f = ramp tEff 5 13 23 36
        arcY = if tEff >= 7 && tEff <= 21 then -18 else 0
    in (((distX - 18) * f) `div` 100, (distY * f) `div` 100 + arcY, 2, if tEff >= 7 && tEff <= 18 then 2 else 0)
  MGroundSlam ->
    let stepX = if tEff < 6 then tEff * 5 else if tEff <= 22 then 30 else max 0 (36 - tEff) * 2
        hopY  = if tEff >= 5 && tEff <= 13 then let u = tEff - 5 in -(u * (8 - u)) * 2 else 0
    in (stepX, hopY, 2, if tEff >= 6 && tEff <= 13 then 1 else 0)
  MThrownWeapon ->
    let stepX = if tEff < 6 then -(tEff * 2) else if tEff <= 22 then 24 else max 0 (36 - tEff) * 2
    in (stepX, 0, 2, 0)
  MLevitateCast ->
    let hover = if tEff < 26 then -(min 20 (tEff * 2)) else -(max 0 (36 - tEff) * 2)
    in (16, hover, 7, 0)
  MHopBonk ->
    let f = ramp tEff 5 13 21 36
        hop = if tEff >= 5 && tEff <= 15 then -(abs ((tEff - 10) * 3) - 18) else 0
    in ((distX * f) `div` 100, (distY * f) `div` 100 - max 0 (18 - abs (hop)), 2, 0)
  MGuardBrace -> (0, 0, 4, 0)
  where
    ramp t a b c d
      | t < a     = negate (t * 4)
      | t < b     = (100 * (t - a)) `div` max 1 (b - a)
      | t <= c    = 100
      | otherwise = (100 * max 0 (d - t)) `div` max 1 (d - c)

combatStage :: Battle -> Int -> Int -> Int -> IO ()
combatStage b frame sx sy = do
  let curAct = case bPhase b of
        Perform q idx t -> Just (q !! idx, t)
        _               -> Nothing
      choosingHero = case bPhase b of
        ChooseCmd    hi _ _   -> Just hi
        ChooseTarget hi _ _ _ -> Just hi
        _                     -> Nothing
      impT = impactFrame b
      nH = length (bHeroes b)
      nF = length (bFoes b)
      inChain = case curAct of
        Just (HeroAct _, t) -> bChainLen b >= 2 && bChainStep b >= 2 && t >= 4 && t <= impT + 14
        _ -> False
  when inChain $ vfx 8 0 0 gold 100 frame

  forM_ (zip [0..] (bHeroes b)) $ \(hi, h) -> do
    let (bx, by) = heroSlotPos (bForm b) nH hi
        stepForward = if choosingHero == Just hi then 28 else 0
        acting = case curAct of Just (HeroAct i, _) -> i == hi; _ -> False
        t = case curAct of Just (_, ft) -> ft; _ -> 0
        m = if acting then effectiveMove h b else hMove h
        style = moveMotion m
        isSparkPause = acting && bSparkNow b /= Nothing && t >= 4 && t < 24
        liveF = livingFoeIndices b
        tgtF = if hTarget h `elem` liveF then hTarget h else head (liveF ++ [0])
        (tx, ty) = foeSlotPos nF tgtF
        distX = (tx - 78) - bx
        distY = ty - by
        tEff = if bSparkNow b /= Nothing then max 0 (t - 14) else t
        (moveX, moveY, mPose, afterCount) =
          if not acting then (stepForward, 0, 0, 0)
          else if isSparkPause then (26, 0, 7, 0)
          else computeMotion style distX distY tEff
        foeHitting = case curAct of
          Just (FoeAct _, ft) -> ft >= 14 && ft <= 24 && hLoss h > 0
          _ -> False
        pose = case bPhase b of
          Victory _ | hHP h > 0 -> 6
          Won       | hHP h > 0 -> 6
          _ | hHP h <= 0 -> 3
            | foeHitting && not (isGuardMove (hMove h)) -> 3
            | acting -> mPose
            | isGuardMove (hMove h) && (case curAct of Just (FoeAct _, _) -> True; _ -> False) -> 4
            | hHP h * 4 <= hMaxHP h -> 8
            | otherwise -> 0
        ax = bx + moveX + sx
        ay = by + moveY + sy
        animF = if acting then tEff
                else if foeHitting then t
                else frame + hi * 17
    -- Dynamic multi-afterimage trail based on technique choreography!
    when (acting && not isSparkPause && afterCount > 0) $
      forM_ [1..afterCount] $ \k ->
        actorAlpha (heroActorId (hId h)) (ax - k * 24) (ay - k * 2) 124 pose animF (max 25 (110 - k * 22))
    actor (heroActorId (hId h)) ax ay 124 pose animF
    when (pose == 4) $ vfx 7 ax ay (if hMove h == Parry || hMove h == CounterStance then gold else teal) 50 frame
    when isSparkPause $ vfx 5 ax (ay - 114) gold 120 (t - 4)
    -- Ranged projectile VFX for Tomahawk (spinning axe flying from hero to foe!)
    when (acting && m == Tomahawk && not isSparkPause && tEff >= 6 && tEff <= 16) $ do
      let prog = (tEff - 6) * 10
          pxA = ax + ((tx - ax) * prog) `div` 100
          pyA = (ay - 48) + (((ty - 48) - (ay - 48)) * prog) `div` 100 - (prog * (100 - prog)) `div` 70
      vfx 11 pxA pyA red 40 tEff
    -- Support / SpiritGift golden glow on allies
    when (acting && m == SpiritGift && t >= impT && t <= impT + 20) $
      forM_ (zip [0..] (bHeroes b)) $ \(ji, ju) ->
        when (hHP ju > 0) $ do
          let (jx, jy) = heroSlotPos (bForm b) nH ji
          vfx 3 jx jy gold 32 (t - impT)
    case curAct of
      Just (HeroAct _, ft) | ft >= impT && ft <= impT + 22 && hHeal h > 0 -> do
        vfx 3 ax ay teal 34 (ft - impT)
        let ry = ay - 98 - (ft - impT)
        label (ax - 18) (ry + 2) 28 ink ("+" ++ show (hHeal h))
        label (ax - 20) ry 28 teal ("+" ++ show (hHeal h))
      Just (FoeAct _, ft) | ft >= 14 && ft <= 34 && hLoss h > 0 -> do
        let ry = ay - 98 - (ft - 14)
            txt = (if isGuardMove (hMove h) then "防 " else "") ++ show (hLoss h)
        label (ax - 22) (ry + 2) 28 ink txt
        label (ax - 24) ry 28 (if isGuardMove (hMove h) then teal else red) txt
      _ -> pure ()

  forM_ (zip [0..] (bFoes b)) $ \(fi, f) -> do
    let (fx0, fy0) = foeSlotPos nF fi
        acting = case curAct of Just (FoeAct i, _) -> i == fi; _ -> False
        t = case curAct of Just (_, ft) -> ft; _ -> 0
        foeLunge = acting && not (fStunned f && heavyTurn b)
        dx | foeLunge && t >= 6 && t < 14 = -((t - 6) * 24)
           | foeLunge && t >= 14 && t <= 20 = -192
           | foeLunge && t > 20 = -(max 0 (36 - t) * 12)
           | otherwise = 0
        heroHitting = case curAct of
          Just (HeroAct _, ft) -> ft >= impT && ft <= impT + 16 && fLoss f > 0
          _ -> False
        flinch = if heroHitting then (if even t then 7 else -5) else 0
        fx = fx0 + dx + flinch + sx
        fy = fy0 + sy
        scale = if fKind f `elem` [2, 3, 4] then 164 else 132
        pose | heroHitting = 3 | foeLunge = 2 | otherwise = 0
    when (fHP f > 0 || heroHitting) $ do
      actor (foeActorId (fKind f)) fx fy scale pose (if acting then t else frame + fi * 23)
      when (fHP f > 0 && choosingHero /= Nothing) $ do
        box (fx - 52) (fy + 8) 104 5 slate
        box (fx - 52) (fy + 8) (max 1 (104 * fHP f `div` max 1 (fMaxHP f))) 5 red
        label (fx - 52) (fy + 15) 13 ivory (foeName (fKind f))
      when heroHitting $ case curAct of
        Just (HeroAct hi, ft) -> do
          let age = ft - impT
              h = bHeroes b !! hi
              m = effectiveMove h b
              (vKind, vCol, vSize) = moveVfx m
          when (age <= 18) $ do
            vfx vKind fx (fy - 52) vCol vSize age
            when (m == BellCrush) $ vfx 2 fx (fy - 22) gold 86 age
          let dyNum = fy - 120 - age * 2
          label (fx - 18) (dyNum + 2) 36 ink (show (fLoss f))
          label (fx - 20) dyNum 36 (if bChainLen b >= 2 || bSparkNow b /= Nothing then gold else ivory) (show (fLoss f))
          when (fStunned f && heavyTurn b && age <= 18) $
            label (fx - 34) (dyNum - 24) 18 cyan "BREAK!"
        _ -> pure ()
