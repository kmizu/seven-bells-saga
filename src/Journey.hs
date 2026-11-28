module Journey where

import Battle
  ( Battle, Encounter(..), Formation(..), HeroId(..), Move(..)
  , learnedMoves, newBattle, outcome, tickBattle
  )
import Data.Bits ((.&.))
import Data.List (find, nub)

data Place
  = AshbellTown      -- 西：灰鐘自由市・広場（街）
  | AshbellLevee     -- 西：灰鐘・河岸の堤道（街道）
  | MistriaPier      -- 北：翠霧公国・霧の古桟橋（港町・スズ加入）
  | MistriaHighland  -- 北：翠霧公国・高原街道（第一の蒼鐘ボス）
  | GalvaMarket      -- 東：鉄鎖国ガルヴァ・沈み市場（市場町・ゲンジ加入）
  | GalvaGate        -- 東：ガルヴァ大水門（第二の蒼鐘ボス）
  | SolarisCity      -- 南：白砂の学術都市ソラリス（砂漠都市・レイラ加入）
  | SolarisCloister  -- 南：ソラリス・星鐘回廊（第三の蒼鐘ボス）
  | AbyssalSanctum   -- 中央：深淵の七鐘聖域（最終決戦地）
  deriving (Eq, Ord, Read, Show, Enum, Bounded)

data Route = Route
  { place      :: Place
  , px         :: Int
  , py         :: Int
  , party      :: [HeroId]
  , formation  :: Formation
  , learned    :: [Move]
  , beaten     :: [Int]
  , bells      :: [Int]        -- 1=Mistria, 2=Galva, 3=Solaris
  , lights     :: [Place]
  , relics     :: [Place]
  , visited    :: [Place]
  , crowns     :: Int
  , weaponTier :: Int          -- 0..3 blacksmith upgrade tier
  } deriving (Eq, Read, Show)

data Story
  = Prologue
  | AshbellIntro
  | NpcStory Place
  | InnStory
  | LampStory Place
  | RelicStory Place
  | SuzuJoin
  | GenjiJoin
  | LeilaJoin
  | BeforeBoss Int
  | AfterBoss Int
  | SanctumUnlock
  | Epilogue
  deriving (Eq, Show)

data Phase
  = Title
  | Chapter Place Int       -- Region title card
  | WorldMap Int            -- Interactive Azure Ring Continent World Map!
  | Walk
  | Shop Int                -- Town Blacksmith / Weapon Forging menu
  | Menu Int                -- Party / Formation / World Lore / Quest menu
  | Talk Story Int
  | Fight Int Battle
  | Fallen Int
  | Credits
  deriving Eq

data World = World
  { phase       :: Phase
  , route       :: Route
  , checkpoint  :: Maybe Route
  , clock       :: Int
  , titleChoice :: Int
  , muted       :: Bool
  , moving      :: Bool
  , dashing     :: Bool
  , facing      :: Int
  , trail       :: [(Int, Int, Int)]
  }

data Page = Page String String String

data Symbol = Symbol
  { ident :: Int
  , sKind :: Int      -- 0..5 -> actor 5..10
  , sx    :: Int
  , sy    :: Int
  , sBoss :: Bool
  }

data NpcKind = NpcTalk Story | NpcShop | NpcInn deriving (Eq, Show)

data Npc = Npc
  { npcPlace :: Place
  , npcActor :: Int   -- 2=Suzu, 3=Genji, 4=Leila, 11=villager
  , npcX     :: Int
  , npcY     :: Int
  , npcName  :: String
  , npcKind  :: NpcKind
  }

data MapNode = MapNode
  { mnPlace  :: Place
  , mnNation :: String
  , mnTitle  :: String
  , mnDesc   :: String
  , mnX      :: Int
  , mnY      :: Int
  , mnNeed3  :: Bool
  }

worldWidth :: Int
worldWidth = 1800

worldNodes :: [MapNode]
worldNodes =
  [ MapNode AshbellTown    "西：灰鐘自由市"       "灰鐘自由市・広場"     "運河と灯りの港町。宿屋・鍛冶屋・堤道へ。"         236 248 False
  , MapNode MistriaPier    "北：翠霧の公国"       "ミストリア・古桟橋"   "濃霧に包まれた水術の国。灯守スズと第一の蒼鐘。"   540 126 False
  , MapNode GalvaMarket    "東：鉄鎖の城塞都市"   "ガルヴァ・沈み市場"   "鋼鉄と大水門の職人国。老槍ゲンジと第二の蒼鐘。"   758 212 False
  , MapNode SolarisCity    "南：白砂の学術都市"   "ソラリス・オアシス"   "星詠みと太陽術の都。星弓レイラと第三の蒼鐘。"     544 412 False
  , MapNode AbyssalSanctum "中央：蒼海の大渦"     "深淵の七鐘聖域"       "三つの蒼鐘が共鳴するとき開く太古の決戦聖域。"     486 262 True
  ]

initialRoute :: Route
initialRoute = Route
  { place      = AshbellTown
  , px         = 220
  , py         = 375
  , party      = [Nagi, Akari]
  , formation  = FerryLine
  , learned    = []
  , beaten     = []
  , bells      = []
  , lights     = []
  , relics     = []
  , visited    = [AshbellTown]
  , crowns     = 80
  , weaponTier = 0
  }

initial :: Maybe Route -> World
initial saved = World
  { phase       = Title
  , route       = initialRoute
  , checkpoint  = saved
  , clock       = 0
  , titleChoice = maybe 0 (const 1) saved
  , muted       = False
  , moving      = False
  , dashing     = False
  , facing      = 1
  , trail       = []
  }

-- (Region tag, Area name, Subtitle, Scene ID 1..9)
placeInfo :: Place -> (String, String, String, Int)
placeInfo AshbellTown     = ("灰鐘自由市",   "灰鐘自由市・広場",     "冒険の始まり・港の鍛冶と酒場",   1)
placeInfo AshbellLevee    = ("灰鐘自由市",   "河岸の堤道",           "蒼海へ続く石畳の海道",           2)
placeInfo MistriaPier     = ("翠霧の公国",   "霧の古桟橋",           "灯守スズと濃霧の港",             3)
placeInfo MistriaHighland = ("翠霧の公国",   "翠霧の高原街道",       "第一の蒼鐘が眠る霧の峡谷",       4)
placeInfo GalvaMarket     = ("鉄鎖国ガルヴァ","沈み市場の石段",      "老槍ゲンジと水の都",             5)
placeInfo GalvaGate       = ("鉄鎖国ガルヴァ","ガルヴァ大水門",       "第二の蒼鐘を鎖す鉄衛の砦",       8)
placeInfo SolarisCity     = ("学術都市ソラリス","白砂の街ソラリス",   "星弓使いレイラと太陽のオアシス", 6)
placeInfo SolarisCloister = ("学術都市ソラリス","星鐘の下層回廊",     "第三の蒼鐘と星詠みの遺跡",       7)
placeInfo AbyssalSanctum  = ("大内海・中央", "深淵の七鐘聖域",       "七つの鐘が響く最終決戦地",       9)

isTown :: Place -> Bool
isTown p = p `elem` [AshbellTown, MistriaPier, GalvaMarket, SolarisCity]

sanctumOpen :: Route -> Bool
sanctumOpen r = all (`elem` bells r) [1, 2, 3]

objectiveText :: Route -> String
objectiveText r
  | sanctumOpen r && place r /= AbyssalSanctum =
      "三つの蒼鐘が共鳴！ 世界地図(Q)から中央の『深淵の七鐘聖域』へ！"
  | place r == AbyssalSanctum =
      "最奥の『灰鐘の番人』を打ち破り、七つの蒼鐘を鳴らせ！"
  | otherwise =
      "四国を旅して仲間を集め、三つの蒼鐘を解放せよ（現在 " ++ show (length (bells r)) ++ " / 3）"

synopsisText :: Route -> [String]
synopsisText r =
  [ "蒼環大陸の四国（灰鐘・翠霧・ガルヴァ・ソラリス）を守る『七つの蒼鐘』が沈黙し、"
  , "大内海の中心から異界の嵐『灰潮』が溢れ出そうとしている。"
  , "自由地図(Q)で四国を巡り、5人の仲間と鍛えた武具・閃き奥義で三つの蒼鐘を解放せよ！"
  ] ++
  [ "【進行状況】 仲間 " ++ show (length (party r)) ++ "/5名   解放した蒼鐘 " ++ show (length (bells r)) ++ "/3   所持金 " ++ show (crowns r) ++ "C" ]

-- ============================================================================
-- LONG-FORM CONTINENTAL SCENARIO DIALOGUE
-- ============================================================================

pages :: Story -> [Page]
pages Prologue =
  [ Page "語り" "蒼い内海を囲む四つの国――『蒼環大陸（アズール・リング）』。"
                "西の灰鐘自由市、北の翠霧公国、東の鉄鎖国ガルヴァ、南の白砂都市ソラリス。"
  , Page "語り" "古より大陸各地に据えられた『七つの蒼鐘』が、海の底の嵐を鎮めてきた。"
                "だが今、各地の鐘が次々と沈黙し、魔物が街道と港を脅かし始めている。"
  , Page "語り" "西の港町・灰鐘自由市で暮らす姉アカリと弟ナギは、消えた父の鐘槌を手に、"
                "四つの国を巡り仲間を集める壮大な冒険へと旅立つ――。"
  ]
pages AshbellIntro =
  [ Page "ナギ" "「姉ちゃん！ 港の鐘だけじゃない、北の翠霧も東のガルヴァも、南のソラリスも鐘が止まったって！」"
                "灰鐘自由市の広場には、各地から逃げ帰った船乗りたちが集まっていた。"
  , Page "アカリ" "「三年前、父さんが海へ消えた時と同じ『灰潮』が大陸じゅうに広がってるんやね……」"
                  "「よっしゃ、うちらで四国を回ろう！ 鍛冶屋で武器も整えて、仲間も集めよ！」"
  , Page "語り" "【『Q』キー、または街の西端からいつでも『世界地図』を開き、四国へ自由に旅立てます！】"
                "【街の鍛冶屋でクラウンを使って武器を強化し、ロマサガ3式の閃きと連携で戦おう！】"
  ]
pages InnStory =
  [ Page "渡し守の宿" "「よく来たね、若い冒険者たち！ 温かいスープと寝床で疲れを癒やしていきな」"
                      "仲間全員の英気が養われ、旅の記録がセーブされた！"
  ]
pages (NpcStory AshbellTown) =
  [ Page "酒場の情報屋" "「いいか、蒼環大陸の異変を止めるには北・東・南の三国にある『蒼鐘』を鳴らす必要がある」"
                        "「北の翠霧には灯守のスズ、東のガルヴァには老槍使いのゲンジ、南のソラリスには星弓のレイラがいるはずだ」"
  , Page "酒場の情報屋" "「どの国から回っても構わん！ 腕に自信がなければ、まずは東の河岸堤道で技を閃いてクラウンを稼ぎな！」"
                        "（『Q』キーでいつでも世界地図を開いて別の国へ移動できます）"
  ]
pages (NpcStory AshbellLevee) =
  [ Page "渡し守の老人" "「この堤道は灰鐘の外れの海道だ。魔物が出るから、武器を左右キーで切り替えながら技を閃くといい」"
                        "「クラウンが貯まったら街の鍛冶屋で武器を鍛えてもらうんだぞ！」"
  ]
pages (NpcStory MistriaPier) =
  [ Page "翠霧の漁師" "「北の高原街道の奥に、第一の蒼鐘があるんだが……巨大な『潮呑みの主』が居座ってな」"
                      "「灯守のスズちゃんと力を合わせて、どうか翠霧の霧を晴らしてくれ！」"
  ]
pages (NpcStory GalvaMarket) =
  [ Page "ガルヴァの親方" "「大水門の鉄衛が暴走しやがって、運河が完全に塞がっちまった！」"
                        "「ゲンジの旦那の槍とあんたらの連携なら、きっと第二の蒼鐘を取り戻せる！」"
  ]
pages (NpcStory SolarisCity) =
  [ Page "星見の学者" "「ようこそ白砂の学術都市ソラリスへ！ ここは太陽術と星弓の都です」"
                      "「東の『星鐘回廊』に第三の蒼鐘があります。レイラ殿と共に星図の乱れを正してください！」"
  ]
pages (NpcStory _) =
  [ Page "旅人" "「三つの蒼鐘が鳴り響けば、大内海の中心にある『深淵の七鐘聖域』への海路が開くという伝説がある……」"
                "「5人の仲間が揃えば、きっと深淵の嵐にも打ち勝てるはずだ！」"
  ]
pages SuzuJoin =
  [ Page "スズ" "「アカリさん、ナギ君！ 灰鐘からこの翠霧の公国まで来てくれたのですね！」"
                "霧の古桟橋で灯杖を構える少女・スズが微笑んだ。"
  , Page "スズ" "「公国の『第一の蒼鐘』が魔物に蝕まれてしまいました。私も連れていってください！"
                "　『水の術』と『灯の術』で、みんなの旅を支えます！」"
  , Page "語り" "【スズが仲間に加わった！（3人目） 戦闘メニューの左右キーで『水の術』『灯の術』が使える！】"
                "東の高原街道へ進み、第一の蒼鐘を解放しよう！"
  ]
pages GenjiJoin =
  [ Page "ゲンジ" "「おう、灰鐘のガキどもじゃねえか！ ガルヴァまで来るとは度胸があるな！」"
                  "沈み市場の石段で、歴戦の船大工・ゲンジが銛槍を肩に担いで笑った。"
  , Page "ゲンジ" "「お前らの親父とは昔、大水門を一緒に造った仲だ。今の異変、ただ事じゃねえ。"
                  "　俺も同行するぜ！ 槍と大剣の技で、ガルヴァの『第二の蒼鐘』を奪い返すぞ！」"
  , Page "語り" "【ゲンジが仲間に加わった！（4人目） 槍『水門番の銛槍』と大剣『船大工の大刀』を使いこなす！】"
                "東のガルヴァ大水門へ進み、第二の蒼鐘を解放しよう！"
  ]
pages LeilaJoin =
  [ Page "レイラ" "「あら、あなたがたが灰鐘から旅をしてきた『鐘の担い手』ね！ 私はソラリスの星詠み弓士・レイラ」"
                  "白砂のオアシス広場に、黄金の星弓を手にした快活な女性が現れた。"
  , Page "アカリ" "「レイラさん！ ソラリスの第三の蒼鐘も止まってるって聞いたんやけど……」"
                  "レイラは星弓の弦を弾き、凛と微笑んだ。"
  , Page "レイラ" "「ええ、東の『星鐘回廊』に鎖霊たちが巣食っているわ。私もパーティに加えて！"
                  "　私の『白砂の星弓』と『太陽の術』があれば、5人連携でどんな魔物も射抜いてみせるわ！」"
  , Page "語り" "【レイラが仲間に加わった！（5人目・フルパーティ完成！） 弓技と『太陽の術』が解放！】"
                "東の星鐘回廊へ進み、第三の蒼鐘を解放しよう！"
  ]
pages (LampStory _) =
  [ Page "導灯の点火" "導灯に温かい火を移した！ 街道と海路に確かな道標が灯る。"
                      "【旅の記録がセーブされ、ボーナス 30 クラウンを発見した！】"
  ]
pages (RelicStory _) =
  [ Page "古の守り鐘" "旅の途中で古の青銅守り鐘を発見した！"
                      "【パーティ全員の最大HPが＋１５上昇した！】"
  ]
pages (BeforeBoss 1) =
  [ Page "潮呑みの主" "翠霧の高原街道の最奥――第一の蒼鐘の前で、巨大な河神の妖『潮呑みの主』が咆哮した！"
                      "「……霧ヲ晴ラス者ハ、呑ミ込ム……！」"
  , Page "スズ" "「ここが正念場です！ 強打の予兆が来たら、みんなの連携で崩しましょう！」"
                "第一の蒼鐘を懸けた戦いが始まる！"
  ]
pages (AfterBoss 1) =
  [ Page "語り" "潮呑みの主が霧散し、翠霧の公国に澄み渡る『第一の蒼鐘』の響きが轟いた！"
                "高原を閉ざしていた濃霧が晴れ、遠く蒼海の中央に光の柱が立つ！"
  , Page "スズ" "「やりました！ 第一の蒼鐘が蘇りましたわ。次は世界地図(Q)から他の国へ向かいましょう！」"
                "【第一の蒼鐘を解放！ 報酬 150 クラウン獲得！】"
  ]
pages (BeforeBoss 2) =
  [ Page "鎖巻きの鉄衛" "ガルヴァ大水門の鎖柱を握る巨大鉄衛が、赤熱の覗き窓を光らせて立ち塞がった！"
                        "ゴォォン……と重厚な鐘の唸りが渓谷に響く。"
  , Page "ゲンジ" "「硬い装甲だが、俺らの連携と鍛えた武具なら叩き割れる！ 行くぞ！」"
                  "第二の蒼鐘を懸けた戦いが始まる！"
  ]
pages (AfterBoss 2) =
  [ Page "語り" "鎖巻きの鉄衛が崩れ落ち、ガルヴァ大水門の『第二の蒼鐘』が高らかに鳴り響いた！"
                "止まっていた巨大な水車と運河が再び動き出し、鉄の都に歓声が上がる！"
  , Page "ゲンジ" "「見事だ！ これで第二の蒼鐘も戻ったな。世界地図(Q)で次の国を目指すぜ！」"
                  "【第二の蒼鐘を解放！ 報酬 200 クラウン獲得！】"
  ]
pages (BeforeBoss 3) =
  [ Page "星鐘の鎖霊群" "星鐘回廊の最奥で、三体の古き鎖霊が第三の蒼鐘を縛り上げていた！"
                        "蒼白い霊炎が石柱を舐め、星図の床が激しく揺れる。"
  , Page "レイラ" "「ふふ、絶好の的ね！ 私の星弓と太陽の術で、まとめて照らし出してあげるわ！」"
                  "第三の蒼鐘を懸けた戦いが始まる！"
  ]
pages (AfterBoss 3) =
  [ Page "語り" "鎖霊たちが光に還り、ソラリスの『第三の蒼鐘』が砂漠の夜空へ響き渡った！"
                "白砂のオアシスに満天の星々が降り注ぐ！"
  , Page "レイラ" "「完璧ね！ さあ、世界地図(Q)を見て――蒼海の中心へ道が開くはずよ！」"
                  "【第三の蒼鐘を解放！ 報酬 220 クラウン獲得！】"
  ]
pages SanctumUnlock =
  [ Page "語り" "――ゴォォォン……！ 北・東・南、三つの蒼鐘の響きが蒼海の中央でひとつに重なった！"
                "大渦が割れ、太古の『深淵の七鐘聖域』へ渡る光の海路が出現した！"
  , Page "アカリ" "「いよいよ最後の決戦やね……！ みんな、武器の強化と陣形を整えて、世界地図(Q)から七鐘聖域へ行こう！」"
                  "【世界地図に『深淵の七鐘聖域』が解放された！】"
  ]
pages (BeforeBoss 9) =
  [ Page "灰鐘の番人" "深淵の七鐘聖域――七つの大鐘の下で、父の潜水鎧『灰鐘の番人』が鎖霊を従えて立ち上がった！"
                      "「……七ツノ鐘ヲ、試ス……蒼環ノ未来ヲ、示セ……！」"
  , Page "ナギ" "「父ちゃん！ 僕ら、四国を旅して最高の仲間とここまで来たよ！」"
                "アカリ、ナギ、スズ、ゲンジ、レイラ――5人が武器を構え、最終決戦が始まる！"
  ]
pages (BeforeBoss _) =
  [ Page "強敵" "強大な魔物が立ち塞がった！" "全員、武器を構えよ！" ]
pages (AfterBoss _) = pages Epilogue
pages Epilogue =
  [ Page "語り" "五人の渾身の連携が深淵の嵐を切り裂き、聖域に据えられた『七つ目の大蒼鐘』が鳴り響いた！"
                "蒼海を覆っていた灰潮の暗雲が晴れ、四つの国すべてに黄金の朝日が差し込む。"
  , Page "ナギ" "「……おつかれさん、父ちゃん。もう海は静かになったよ」"
                "役目を終えた潜水鎧から静かに光が昇り、遠い灰鐘の港へと帰っていった。"
  , Page "スズ" "「翠霧の霧も、ガルヴァの水門も、ソラリスの星図も……すべてが美しく蘇りましたね」"
                "ゲンジが槍を肩に担ぎ、レイラが星弓を高く掲げて笑う。"
  , Page "アカリ" "「さあ、灰鐘自由市へ帰ろう！ 母さんの待つ港で、盛大に祝杯をあげようや！」"
                  "五人の冒険者たちの航跡が、穏やかな蒼海にいつまでも輝いていた――。"
  ]

-- ============================================================================
-- WORLD ENTITIES: Towns (Smithy / Inn / NPCs), Fields, Lamps, Relics, Bosses
-- ============================================================================

lampPosition :: Place -> Maybe (Int, Int)
lampPosition AshbellLevee    = Just (860, 294)
lampPosition MistriaHighland = Just (760, 296)
lampPosition GalvaGate       = Just (720, 296)
lampPosition SolarisCloister = Just (840, 296)
lampPosition AbyssalSanctum  = Just (680, 296)
lampPosition _               = Nothing

relicPosition :: Place -> Maybe (Int, Int)
relicPosition AshbellLevee    = Just (1240, 422)
relicPosition MistriaHighland = Just (1120, 424)
relicPosition GalvaGate       = Just (1060, 420)
relicPosition SolarisCloister = Just (1180, 422)
relicPosition _               = Nothing

fieldNpcs :: Route -> [Npc]
fieldNpcs r = case place r of
  AshbellTown ->
    [ Npc AshbellTown 11 460  334 "渡し守の宿（全回復）" NpcInn
    , Npc AshbellTown 11 840  334 "灰鐘鍛冶屋（武器強化）" NpcShop
    , Npc AshbellTown 11 1240 342 "酒場の情報屋" (NpcTalk (NpcStory AshbellTown))
    ]
  AshbellLevee ->
    [ Npc AshbellLevee 11 300 326 "渡し守の老人" (NpcTalk (NpcStory AshbellLevee)) ]
  MistriaPier ->
    [ Npc MistriaPier 11 420 334 "翠霧の宿（全回復）" NpcInn
    , Npc MistriaPier 11 1120 340 "翠霧の漁師" (NpcTalk (NpcStory MistriaPier))
    ] ++ [ Npc MistriaPier 2 760 356 "灯守スズ" (NpcTalk SuzuJoin) | Suzu `notElem` party r ]
  GalvaMarket ->
    [ Npc GalvaMarket 11 440 334 "ガルヴァ鍛冶屋（武器強化）" NpcShop
    , Npc GalvaMarket 11 1180 342 "ガルヴァの親方" (NpcTalk (NpcStory GalvaMarket))
    ] ++ [ Npc GalvaMarket 3 800 358 "老槍ゲンジ" (NpcTalk GenjiJoin) | Genji `notElem` party r ]
  SolarisCity ->
    [ Npc SolarisCity 11 420 334 "オアシス宿（全回復）" NpcInn
    , Npc SolarisCity 11 820 334 "太陽の鍛冶工房（武器強化）" NpcShop
    , Npc SolarisCity 11 1280 340 "星見の学者" (NpcTalk (NpcStory SolarisCity))
    ] ++ [ Npc SolarisCity 4 640 358 "星弓レイラ" (NpcTalk LeilaJoin) | Leila `notElem` party r ]
  _ -> []

symbols :: Route -> Int -> [Symbol]
symbols r time = filter ((`notElem` beaten r) . ident) $ case place r of
  AshbellLevee ->
    [ Symbol 10 0 (640 + swing 90 0)   (368 + swing 24 20) False
    , Symbol 11 1 (1180 + swing 100 60)(382 + swing 26 90) False
    ]
  MistriaHighland ->
    [ Symbol 12 0 (520 + swing 85 15)  (365 + swing 28 40) False
    , Symbol 13 1 (980 + swing 95 70)  (375 + swing 28 110) False
    , Symbol 1  3 1560 365 True        -- Region Boss 1: 潮呑みの主
    ]
  GalvaGate ->
    [ Symbol 14 5 (560 + swing 90 30)  (365 + swing 28 50) False
    , Symbol 15 1 (1020 + swing 95 80) (380 + swing 26 20) False
    , Symbol 2  4 1560 365 True        -- Region Boss 2: 鎖巻きの鉄衛
    ]
  SolarisCloister ->
    [ Symbol 16 5 (580 + swing 90 10)  (365 + swing 30 60) False
    , Symbol 17 0 (1060 + swing 90 95) (378 + swing 28 30) False
    , Symbol 3  5 1560 365 True        -- Region Boss 3: 星鐘の鎖霊群
    ]
  AbyssalSanctum ->
    [ Symbol 18 5 (740 + swing 85 45)  (368 + swing 26 80) False
    , Symbol 9  2 1520 365 True        -- Final Boss: 灰鐘の番人＋鎖霊×2
    ]
  _ -> []
  where
    swing amp off =
      let n = (time + off) `mod` 260
      in amp * (abs (n - 130) - 65) `div` 65

encounterFor :: Place -> Int -> Encounter
encounterFor loc eid =
  let (_, nm, _, sc) = placeInfo loc
      bSc = sc + 11
  in case eid of
    1 -> Encounter bSc "翠霧の高原  ／  蒼鐘ボス" True  [3, 0]    150
    2 -> Encounter bSc "ガルヴァ大水門 ／ 蒼鐘ボス" True [4, 5]   200
    3 -> Encounter bSc "星鐘回廊  ／  蒼鐘ボス"   True  [5, 5, 5] 220
    9 -> Encounter bSc "深淵の七鐘聖域 ／ 最終決戦" True [5, 2, 5] 500
    10 -> Encounter bSc (nm ++ " ／ 交戦") False [0, 0]     55
    11 -> Encounter bSc (nm ++ " ／ 交戦") False [0, 1]     70
    12 -> Encounter bSc (nm ++ " ／ 交戦") False [0, 5]     75
    13 -> Encounter bSc (nm ++ " ／ 交戦") False [1, 5]     85
    14 -> Encounter bSc (nm ++ " ／ 交戦") False [5, 5]     95
    15 -> Encounter bSc (nm ++ " ／ 交戦") False [1, 0, 5]  110
    16 -> Encounter bSc (nm ++ " ／ 交戦") False [5, 1]     100
    17 -> Encounter bSc (nm ++ " ／ 交戦") False [0, 5, 1]  115
    _  -> Encounter bSc (nm ++ " ／ 交戦") False [5, 1, 5]  130

shopCost :: Int -> Int
shopCost 0 = 100
shopCost 1 = 220
shopCost 2 = 380
shopCost _ = 0

shopTierName :: Int -> String
shopTierName 0 = "初期武具（青銅）"
shopTierName 1 = "蒼鋼鍛造 (+1 / 攻撃+18%)"
shopTierName 2 = "星鉄鍛造 (+2 / 攻撃+36%)"
shopTierName _ = "蒼鐘の神器 (+3 / 攻撃+55%)"

nearPoint :: Route -> (Int, Int) -> Int -> Bool
nearPoint r (x, y) rad =
  let dx = px r - x; dy = py r - y
  in dx * dx + dy * dy <= rad * rad

nearLamp :: Route -> Bool
nearLamp r = case lampPosition (place r) of
  Just pos -> place r `notElem` lights r && nearPoint r pos 64
  Nothing  -> False

nearRelic :: Route -> Bool
nearRelic r = case relicPosition (place r) of
  Just pos -> place r `notElem` relics r && nearPoint r pos 58
  Nothing  -> False

nearNpc :: Route -> Maybe Npc
nearNpc r = find (\n -> nearPoint r (npcX n, npcY n) 70) (fieldNpcs r)

has :: Int -> Int -> Bool
has mask bit = mask .&. bit /= 0

asCheckpoint :: Route -> World -> World
asCheckpoint r w = w { route = r, checkpoint = Just r }

hpBonusFor :: Route -> Int
hpBonusFor r = length (relics r) * 15

-- ============================================================================
-- STATE MACHINE
-- ============================================================================

step :: Int -> Int -> World -> World
step held pressed old = case phase old of
  Title
    | ok && titleChoice w == 1, Just r <- checkpoint w ->
        w { phase = Walk, route = r, trail = [], facing = 1 }
    | ok ->
        w { phase = Talk Prologue 0, route = initialRoute, trail = [], facing = 1 }
    | (has pressed 1 || has pressed 2) && checkpoint w /= Nothing ->
        w { titleChoice = 1 - titleChoice w }
    | otherwise -> w

  Chapter loc timer
    | ok || timer >= 110 ->
        case loc of
          AshbellTown | AshbellTown `notElem` visited (route w) || null (beaten (route w)) && length (visited (route w)) == 1 ->
            asCheckpoint (route w) w { phase = Talk AshbellIntro 0 }
          _ -> asCheckpoint (route w) w { phase = Walk }
    | otherwise -> w { phase = Chapter loc (timer + 1) }

  WorldMap sel
    | cancel || openMap -> w { phase = Walk }
    | has pressed 1 || has pressed 4 -> w { phase = WorldMap ((sel - 1) `mod` length worldNodes) }
    | has pressed 2 || has pressed 8 -> w { phase = WorldMap ((sel + 1) `mod` length worldNodes) }
    | ok ->
        let node = worldNodes !! (sel `mod` length worldNodes)
        in if mnNeed3 node && not (sanctumOpen (route w))
             then w
             else enterPlace (mnPlace node) 180 375 w
    | otherwise -> w

  Shop sel
    | cancel -> w { phase = Walk }
    | has pressed 1 || has pressed 2 -> w { phase = Shop (1 - sel) }
    | ok && sel == 1 -> w { phase = Walk }
    | ok && sel == 0 ->
        let r = route w
            cost = shopCost (weaponTier r)
        in if weaponTier r < 3 && crowns r >= cost
             then let r' = r { crowns = crowns r - cost, weaponTier = weaponTier r + 1 }
                  in asCheckpoint r' w { phase = Shop 0 }
             else w
    | otherwise -> w

  Menu sel
    | cancel || toggleMenu -> w { phase = Walk }
    | has pressed 1 -> w { phase = Menu ((sel - 1) `mod` 4) }
    | has pressed 2 -> w { phase = Menu ((sel + 1) `mod` 4) }
    | ok ->
        let forms = [FerryLine, BelfryWall, ReverseSpear, AzureDragon]
            r' = (route w) { formation = forms !! (sel `mod` 4) }
        in asCheckpoint r' w { phase = Menu sel }
    | otherwise -> w

  Talk story n
    | not ok -> w
    | n + 1 < length (pages story) -> w { phase = Talk story (n + 1) }
    | otherwise -> finishStory story w

  Walk
    | openMap -> w { phase = WorldMap (currentMapIdx (place (route w))) }
    | toggleMenu ->
        let fIx = case formation (route w) of
              FerryLine -> 0; BelfryWall -> 1; ReverseSpear -> 2; AzureDragon -> 3
        in w { phase = Menu fIx }
    | otherwise -> walk held pressed w

  Fight eid b ->
    let b' = tickBattle pressed b
        r  = route w
        enc = encounterFor (place r) eid
        isBellBoss = eid `elem` [1, 2, 3]
        newBells = if isBellBoss then nub (eid : bells r) else bells r
        won = r { beaten = nub (eid : beaten r)
                , bells = newBells
                , learned = learnedMoves b'
                , crowns = crowns r + encCrowns enc
                }
    in case outcome b' of
      1 -> case eid of
             1 -> asCheckpoint won w { phase = Talk (AfterBoss 1) 0 }
             2 -> asCheckpoint won w { phase = Talk (AfterBoss 2) 0 }
             3 -> asCheckpoint won w { phase = Talk (AfterBoss 3) 0 }
             9 -> asCheckpoint won w { phase = Talk Epilogue 0 }
             _ -> asCheckpoint won w { phase = Walk }
      2 -> w { phase = Fallen eid }
      _ -> w { phase = Fight eid b' }

  Fallen eid
    | ok -> begin eid w
    | cancel -> w { phase = Title, titleChoice = 1 }
    | otherwise -> w

  Credits
    | ok -> w { phase = Title, titleChoice = 0 }
    | otherwise -> w
  where
    w = old { clock = clock old + 1, moving = False, dashing = False
            , muted = muted old /= has pressed 64 }
    ok         = has pressed 16
    cancel     = has pressed 32
    toggleMenu = has pressed 128
    openMap    = has pressed 512

currentMapIdx :: Place -> Int
currentMapIdx AshbellTown     = 0
currentMapIdx AshbellLevee    = 0
currentMapIdx MistriaPier     = 1
currentMapIdx MistriaHighland = 1
currentMapIdx GalvaMarket     = 2
currentMapIdx GalvaGate       = 2
currentMapIdx SolarisCity     = 3
currentMapIdx SolarisCloister = 3
currentMapIdx AbyssalSanctum  = 4

finishStory :: Story -> World -> World
finishStory story w =
  let r = route w
  in case story of
    Prologue       -> w { phase = Chapter AshbellTown 0 }
    SuzuJoin       -> asCheckpoint (r { party = nub (party r ++ [Suzu]) }) w { phase = Walk }
    GenjiJoin      -> asCheckpoint (r { party = nub (party r ++ [Genji]) }) w { phase = Walk }
    LeilaJoin      -> asCheckpoint (r { party = nub (party r ++ [Leila]) }) w { phase = Walk }
    BeforeBoss eid -> begin eid w
    AfterBoss k
      | k `elem` [1, 2, 3] && sanctumOpen r && AbyssalSanctum `notElem` visited r ->
          asCheckpoint r w { phase = Talk SanctumUnlock 0 }
      | otherwise -> asCheckpoint r w { phase = Walk }
    Epilogue       -> w { phase = Credits }
    _              -> asCheckpoint r w { phase = Walk }

begin :: Int -> World -> World
begin eid w =
  let r = route w
      enc = encounterFor (place r) eid
      b = newBattle enc (party r) (formation r) (learned r) (hpBonusFor r) (weaponTier r)
  in w { phase = Fight eid b }

walk :: Int -> Int -> World -> World
walk held pressed w
  | has pressed 16, Just npc <- nearNpc r = case npcKind npc of
      NpcTalk st -> w { phase = Talk st 0 }
      NpcShop    -> w { phase = Shop 0 }
      NpcInn     -> asCheckpoint r w { phase = Talk InnStory 0 }
  | has pressed 16 && nearLamp r =
      asCheckpoint (r { lights = nub (loc : lights r), crowns = crowns r + 30 }) w { phase = Talk (LampStory loc) 0 }
  | has pressed 16 && nearRelic r =
      asCheckpoint (r { relics = nub (loc : relics r) }) w { phase = Talk (RelicStory loc) 0 }
  | Just e <- collision =
      if sBoss e then moved { phase = Talk (BeforeBoss (ident e)) 0 }
      else begin (ident e) moved
  -- Auto-recruit companions when walking right up to them
  | loc == MistriaPier && Suzu `notElem` party r && nearPoint r (760, 356) 56 =
      moved { phase = Talk SuzuJoin 0 }
  | loc == GalvaMarket && Genji `notElem` party r && nearPoint r (800, 358) 56 =
      moved { phase = Talk GenjiJoin 0 }
  | loc == SolarisCity && Leila `notElem` party r && nearPoint r (640, 358) 56 =
      moved { phase = Talk LeilaJoin 0 }
  -- East / West Area Transitions or World Map exit!
  | x >= worldWidth - 44 = case eastExit loc of
      Just nextP -> enterPlace nextP 86 y w
      Nothing    -> w { phase = WorldMap (currentMapIdx loc) }
  | x <= 44 = case westExit loc of
      Just prevP -> enterPlace prevP (worldWidth - 96) y w
      Nothing    -> w { phase = WorldMap (currentMapIdx loc) }
  | otherwise = moved
  where
    r = route w
    loc = place r
    axis pos neg = fromEnum (has held pos) - fromEnum (has held neg)
    dx = axis 8 4
    dy = axis 2 1
    isDash = has held 256
    baseSpd = if isDash then 6 else 4
    stride = if dx /= 0 && dy /= 0 then max 3 (baseSpd - 1) else baseSpd
    x = max 34 (min (worldWidth - 34) (px r + dx * stride))
    y = max 286 (min 444 (py r + dy * stride))
    newFace = if dx == 0 then facing w else dx
    isMov = dx /= 0 || dy /= 0
    newTrail = if not isMov then trail w
               else take 64 ((px r, py r, newFace) : trail w)
    moved = w { route = r { px = x, py = y }
              , moving = isMov
              , dashing = isMov && isDash
              , facing = newFace
              , trail = newTrail
              }
    collision = find (\e -> abs (x - sx e) < 34 && abs (y - sy e) < 24) (symbols r (clock w))

eastExit :: Place -> Maybe Place
eastExit AshbellTown     = Just AshbellLevee
eastExit MistriaPier     = Just MistriaHighland
eastExit GalvaMarket     = Just GalvaGate
eastExit SolarisCity     = Just SolarisCloister
eastExit _               = Nothing

westExit :: Place -> Maybe Place
westExit AshbellLevee    = Just AshbellTown
westExit MistriaHighland = Just MistriaPier
westExit GalvaGate       = Just GalvaMarket
westExit SolarisCloister = Just SolarisCity
westExit _               = Nothing

enterPlace :: Place -> Int -> Int -> World -> World
enterPlace nextP nx ny w =
  let r = route w
      firstVisit = nextP `notElem` visited r
      r' = r { place = nextP, px = nx, py = ny, visited = nub (nextP : visited r) }
      nextPhase = if firstVisit then Chapter nextP 0 else Walk
  in asCheckpoint r' w { phase = nextPhase, trail = [] }
