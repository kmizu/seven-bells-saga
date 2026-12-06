module Journey where

import Battle
  ( Battle, Encounter(..), Formation(..), HeroId(..), Move(..)
  , learnedMoves, newBattle, outcome, tickBattle
  )
import Data.Bits ((.&.))
import Data.List (find, nub)

data Place
  = AshbellTown      -- 西：灰鐘自由市（何でも屋《銀星堂》の拠点・リゼ加入）
  | AshbellLevee     -- 西：灰鐘・河岸の海道
  | MistriaPier      -- 北：翠霧の公国・古桟橋（カイン離反＆加入）
  | MistriaHighland  -- 北：翠霧の高原街道（第一の蒼鐘ボス）
  | GalvaMarket      -- 東：鉄鎖国ガルヴァ・沈み市場（ガルド＆バルガス加入）
  | GalvaGate        -- 東：ガルヴァ大水門（第二の蒼鐘ボス）
  | SolarisCity      -- 南：白砂の学術都市ソラリス（フィオナ加入）
  | SolarisCloister  -- 南：ソラリス・星鐘回廊（第三の蒼鐘ボス）
  | AbyssalSanctum   -- 中央：深淵の七鐘聖域（帝国審問官・最終決戦）
  deriving (Eq, Ord, Read, Show, Enum, Bounded)

data Route = Route
  { place        :: Place
  , px           :: Int
  , py           :: Int
  , party        :: [HeroId]     -- First 4 = Active Battle Party, Rest = Reserve (up to 8!)
  , formation    :: Formation
  , learned      :: [Move]
  , beaten       :: [Int]
  , bells        :: [Int]        -- 1=Mistria, 2=Galva, 3=Solaris
  , lights       :: [Place]
  , relics       :: [Place]
  , visited      :: [Place]
  , seenSkits    :: [Int]        -- IDs of watched Tales-style Skits
  , crowns       :: Int
  , weaponTier   :: Int          -- 0..3 blacksmith upgrade tier
  } deriving (Eq, Read, Show)

data Story
  = Prologue
  | AshbellIntro
  | NpcStory Place
  | InnStory
  | LampStory Place
  | RelicStory Place
  | RecruitHero HeroId
  | BeforeBoss Int
  | AfterBoss Int
  | SanctumUnlock
  | Epilogue
  deriving (Eq, Show)

data SkitLine = SkitLine
  { skSpeaker :: HeroId
  , skLine1   :: String
  , skLine2   :: String
  } deriving (Eq, Show)

data SkitDef = SkitDef
  { skId      :: Int
  , skTitle   :: String
  , skCast    :: [HeroId]        -- Up to 4 portraits displayed in the Tales-style skit box
  , skCond    :: Route -> Bool
  , skLines   :: [SkitLine]
  }

data Phase
  = Title
  | Chapter Place Int            -- Region title card
  | WorldMap Int                 -- Interactive Continental World Map
  | Walk
  | Shop Int                     -- Blacksmith / Weapon Forging
  | Menu Int Int (Maybe Int)     -- tab (0=Formation, 1=PartySwap), cursor, selectedSwapIdx
  | Talk Story Int
  | Skit Int Int                 -- skitId, lineIdx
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
  , sKind :: Int      -- 0..5 -> actor 8..13
  , sx    :: Int
  , sy    :: Int
  , sBoss :: Bool
  }

data NpcKind = NpcTalk Story | NpcShop | NpcInn deriving (Eq, Show)

data Npc = Npc
  { npcPlace :: Place
  , npcActor :: Int   -- 0..7=Heroes, 14=villager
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
  [ MapNode AshbellTown    "西：灰鐘自由市"       "灰鐘自由市・広場"     "何でも屋《銀星堂》の拠点。鍛冶屋・宿屋・リゼ。"   236 248 False
  , MapNode MistriaPier    "北：翠霧の公国"       "ミストリア・古桟橋"   "帝国軍が封鎖する霧の港。元諜報員カインと第一の鐘。" 540 126 False
  , MapNode GalvaMarket    "東：鉄鎖国ガルヴァ"   "ガルヴァ・沈み市場"   "強制徴用が続く鉄の都。老槍ガルド＆海賊バルガス。"   758 212 False
  , MapNode SolarisCity    "南：学術都市ソラリス" "ソラリス・オアシス"   "星見の都。帝国計画の闇を知る魔導士フィオナ。"     544 412 False
  , MapNode AbyssalSanctum "中央：蒼海の大渦"     "深淵の七鐘聖域"       "三つの蒼鐘を止めた先に待つ、帝国審問官との決戦。" 486 262 True
  ]

initialRoute :: Route
initialRoute = Route
  { place      = AshbellTown
  , px         = 220
  , py         = 375
  , party      = [Ren, Mizuki, Celes]
  , formation  = FerryLine
  , learned    = []
  , beaten     = []
  , bells      = []
  , lights     = []
  , relics     = []
  , visited    = [AshbellTown]
  , seenSkits  = []
  , crowns     = 90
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

placeInfo :: Place -> (String, String, String, Int)
placeInfo AshbellTown     = ("灰鐘自由市",     "灰鐘自由市・広場",     "何でも屋《銀星堂》と危なっかしい依頼", 1)
placeInfo AshbellLevee    = ("灰鐘自由市",     "河岸の海道",           "灰化が始まった辺境の街道",             2)
placeInfo MistriaPier     = ("翠霧の公国",     "霧の古桟橋",           "帝国軍の封鎖線と離反者カイン",         3)
placeInfo MistriaHighland = ("翠霧の公国",     "翠霧の高原街道",       "第一の蒼鐘が唸る霧の峡谷",             4)
placeInfo GalvaMarket     = ("鉄鎖国ガルヴァ", "沈み市場の石段",       "老槍ガルドと自由海賊バルガス",         5)
placeInfo GalvaGate       = ("鉄鎖国ガルヴァ", "ガルヴァ大水門",       "第二の蒼鐘を守る帝国鉄衛",             8)
placeInfo SolarisCity     = ("学術都市ソラリス","白砂の街ソラリス",    "魔導研究者フィオナと真実の書庫",       6)
placeInfo SolarisCloister = ("学術都市ソラリス","星鐘の下層回廊",      "第三の蒼鐘と星詠みの遺跡",             7)
placeInfo AbyssalSanctum  = ("大内海・中央",   "深淵の七鐘聖域",       "帝国重装審問官・最終決戦",             9)

isTown :: Place -> Bool
isTown p = p `elem` [AshbellTown, MistriaPier, GalvaMarket, SolarisCity]

sanctumOpen :: Route -> Bool
sanctumOpen r = all (`elem` bells r) [1, 2, 3]

objectiveText :: Route -> String
objectiveText r
  | sanctumOpen r && place r /= AbyssalSanctum =
      "三つの蒼鐘を停止！ 世界地図(Q)から中央の『深淵の七鐘聖域』へ！"
  | place r == AbyssalSanctum =
      "帝国重装審問官を倒し、『大鐘計画』に終止符を打て！"
  | otherwise =
      "四国を巡り仲間を集め、帝国の暴走蒼鐘を止めろ（現在 " ++ show (length (bells r)) ++ " / 3）"

synopsisText :: Route -> [String]
synopsisText r =
  [ "ヴァルハリア帝国が推進する『大鐘計画』により、辺境の町々はエーテルを奪われ灰化しつつある。"
  , "元騎士レン(24)と幼馴染ミズキ(23)の何でも屋《銀星堂》は、追われる少女セレスの依頼を引き受け、"
  , "理不尽な現実へ抗うため四国を巡る旅に出た――。C/Tabで最大8名の仲間から4名編成可能！"
  , "【記録】 仲間 " ++ show (length (party r)) ++ "/8名   停止した蒼鐘 " ++ show (length (bells r)) ++ "/3   所持金 " ++ show (crowns r) ++ "C"
  ]

-- ============================================================================
-- TALES-STYLE SKITS (全12話：幼馴染ラブコメ＆大人JRPG掛け合い！)
-- ============================================================================

allSkits :: [SkitDef]
allSkits =
  [ SkitDef 0 "幼馴染の距離感" [Ren, Mizuki, Celes] (\r -> place r == AshbellTown)
      [ SkitLine Celes  "「ねえ、レンさんとミズキさんって……やっぱりご夫婦なんですか？」"
                        "「さっきから財布の管理も食事の心配も、息がぴったりで」"
      , SkitLine Mizuki "「ふ、夫婦じゃないわよセレスちゃん！ ただの幼馴染、腐れ縁ってやつ！」"
                        "（恥ずかしいときの癖で、ミズキはこめかみをぐりぐりと弄る）"
      , SkitLine Ren    "「まあ、小中高どころか独立してからずっと同じ屋根の下だからな。周りからは大体そう見られる」"
                        "「それに、ミズキの飯と経理がなきゃ《銀星堂》は三日で潰れるしな」"
      , SkitLine Mizuki "「……もう。レンってば、そういうこと真顔でサラッと言うんだから……調子狂うわよ」"
                        "（頬を赤らめながらも、どこか嬉しそうに目を逸らした）"
      ]
  , SkitDef 1 "強がりはお見通し" [Ren, Mizuki] (\r -> not (null (beaten r)))
      [ SkitLine Mizuki "「レン。さっきの戦い、左肩かばってたでしょ？ ちゃんと見せて」"
                        "「平気そうな顔して、昔から無理する癖ちっとも治ってないんだから」"
      , SkitLine Ren    "「……伊達に長い付き合いじゃないな。ちょっと掠っただけだって」"
                        "「あんまり心配させたくなかったんだよ」"
      , SkitLine Mizuki "「隠される方がずっと心配なの。……ほら、じっとして。灯の術で治してあげる」"
                        "「あんたが倒れたら、私の帰る場所までなくなっちゃうんだからね」"
      , SkitLine Ren    "「……悪かったよ。ありがとうな、ミズキ」"
                        "（その言葉に、ミズキは小さく微笑んで頷いた）"
      ]
  , SkitDef 2 "危なっかしい依頼人" [Ren, Mizuki, Celes] (\r -> place r == AshbellLevee)
      [ SkitLine Celes  "「ごめんなさい、私ひとりで何とかするつもりだったのに……お二人を巻き込んでしまって」"
                        "「帝国に逆らったら、もう元の暮らしには戻れないかもしれないのに」"
      , SkitLine Ren    "「気にするな。依頼を受けたのは俺たちの意思だ。それに――」"
                        "「帝国に目をつけられた辺境の村がどうなるか、俺は昔いやというほど見てきたからな」"
      , SkitLine Mizuki "「そうよセレスちゃん。レンが一度『やる』って決めたら、もう誰も止められないんだから」"
                        "「それに、あんな危なっかしい子ひとりで放り出したら、寝覚めが悪いもの」"
      ]
  , SkitDef 3 "鍛冶屋の看板娘と姉貴分" [Lize, Mizuki, Ren] (\r -> Lize `elem` party r)
      [ SkitLine Lize   "「いやー、やっぱミズキ姉さんの作る旅のシチューは絶品だな！ レン、お前ほんと果報者だぞ！」"
                        "「さっさと籍入れちまえばいいのに、何モタモタしてんだよ」"
      , SkitLine Mizuki "「ちょっとリゼちゃん！？ 何言い出すのよ急に！」"
                        "（ミズキが真っ赤になってこめかみを押さえる）"
      , SkitLine Ren    "「おいおい、俺だってちゃんとタイミングくらい考えてるさ。……今は帝国片付けるのが先だろ」"
                        "（レンのさらっとした本音に、ミズキの顔がさらに真っ赤になった）"
      , SkitLine Lize   "「おっほー！ 聞いたか今の！？ レンのやつ、もう逃げ道ないぞー！」"
                        "「へへっ、こいつは絶対生きて帰らなきゃな！」"
      ]
  , SkitDef 4 "元騎士と元諜報員" [Ren, Kain, Mizuki] (\r -> Kain `elem` party r)
      [ SkitLine Kain   "「しかし意外だな、レン。元・辺境騎士団の隊長格が、今じゃ何でも屋とは」"
                        "「きれい事で世界は救えない――あんたも、それを知って騎士を辞めたクチだろ？」"
      , SkitLine Ren    "「ああ。法や正義の看板を掲げた連中が、平気で辺境の村を切り捨てるのを見たからな」"
                        "「だからこそ、今は『俺の目の届く範囲』くらいは自分の手で守るって決めてる」"
      , SkitLine Kain   "「……ふん。青臭い理想論じゃなくて、泥を被る覚悟があるってわけか。悪くない」"
                        "「気に入ったよ。あんたの背中は、俺の双剣で預かってやる」"
      , SkitLine Mizuki "「……頼もしいけど、二人ともあんまり物騒なことばっかり言わないでよね」"
                        "（苦笑しながらも、カインを仲間として受け入れるミズキだった）"
      ]
  , SkitDef 5 "旅費のやりくり" [Mizuki, Ren, Gald] (\r -> Gald `elem` party r)
      [ SkitLine Mizuki "「えーっと、宿代に食費、矢の補充に武器の鍛造費……クラウンがいくらあっても足りないわね」"
                        "「レン、また酒場で情報屋にチップ弾みすぎたでしょ？」"
      , SkitLine Ren    "「返す言葉もございません。……でもおかげで大水門の警備体制が掴めたんだ、必要経費ってことで」"
                        "「家計管理は全部ミズキに頭が上がらないよ」"
      , SkitLine Gald   "「はっはっは！ いいじゃねえかレン、しっかりした嫁さんをもらって！」"
                        "「俺も昔は散財して女房に怒られたもんだ。稼ぎは俺の槍で増やしてやるよ！」"
      ]
  , SkitDef 6 "銀髪の学者と星詠みの少女" [Fiona, Celes, Mizuki] (\r -> Fiona `elem` party r)
      [ SkitLine Fiona  "「セレスさん、あなたの持つ星詠みの素養――文献でしか見たことがないほど希少です」"
                        "「帝国があなたを執拗に追っていたのは、古鐘を強制稼働させる生贄にするためでしょう」"
      , SkitLine Celes  "「……私、そんな道具になるために生まれたんじゃない。みんなと生きたいです！」"
                        "「フィオナさん、知識を貸してください。絶対に大鐘計画を止めたいんです」"
      , SkitLine Fiona  "「ええ、もちろんです。学術とは誰かを犠牲にするためのものではありませんから」"
                        "（眼鏡を静かに押し上げ、フィオナは決意を秘めた瞳で頷いた）"
      ]
  , SkitDef 7 "海賊頭領の流儀" [Vargas, Gald, Ren] (\r -> Vargas `elem` party r)
      [ SkitLine Vargas "「ガハハ！ 帝国の連中、大内海に封鎖線なんて張りやがって、海を自分の庭だと勘違いしてるぜ！」"
                        "「レン、お前いい目をしてるな。甘っちょろい坊ちゃんじゃなくて、修羅場を潜った大人の目だ」"
      , SkitLine Gald   "「だろ？ 俺もこいつのそういうところに惚れて槍を担いだんだ」"
                        "「だがなバルガス、酒の飲み過ぎで船を沈めるなよ」"
      , SkitLine Ren    "「頼りにしてるぜ、二人とも。深淵聖域まで海路をぶち抜くのは、あんたらの力が必要だ」"
                        "「報酬は――自由な海を取り戻した後の、特上の祝杯ってことでいいか？」"
      ]
  , SkitDef 8 "星降る夜の約束" [Ren, Mizuki] (\r -> length (bells r) >= 2)
      [ SkitLine Mizuki "「……ねえ、レン。少しだけ、夜風に当たってもいい？」"
                        "「ここまで本当に厳しい旅だったわね。灰化した村を見たとき、正直すごく怖かった」"
      , SkitLine Ren    "「……ああ。俺も正直、綺麗なだけの旅にはできないと思ってた。巻き込んで悪かったな、ミズキ」"
                        "「でも、お前が隣にいてくれたから、俺は自分を失わずに済んだんだ」"
      , SkitLine Mizuki "「……ずるいよ、レン。そんなこと言われたら、私……」"
                        "「ねえ。もしこの戦いが全部終わって、無事に灰鐘へ帰れたら……ちゃんと、聞いてほしいことがあるの」"
      , SkitLine Ren    "「わかってる。……俺からも、ずっと言えずにいたことがあるんだ」"
                        "「だから絶対、ふたりで生きて帰ろうな」"
      ]
  , SkitDef 9 "8人全員集合！" [Ren, Mizuki, Celes, Vargas] (\r -> length (party r) >= 8)
      [ SkitLine Vargas "「おいおい、気づけば俺たち8人の大所帯じゃねえか！ 帝国も真っ青だな！」"
                        "「誰が前線に出ても負ける気がしねえぜ！」"
      , SkitLine Celes  "「最初は私ひとりだったのに……こんなに頼もしい仲間たちが集まってくれて、夢みたいです！」"
                        "「レンさん、ミズキさん、本当にありがとうございます！」"
      , SkitLine Ren    "「礼を言うのは決着をつけてからだ。よし、編成（C/Tab）でベストメンバーを組んで、最後の聖域へ乗り込むぞ！」"
                        "「誰ひとり欠けずに、全員で帰る。――いいな！」"
      ]
  ]

availableSkit :: Route -> Maybe SkitDef
availableSkit r = find (\s -> skId s `notElem` seenSkits r && skCond s r) allSkits

-- ============================================================================
-- MAIN STORY DIALOGUE (Mature, Grounded JRPG with Harsh Stakes & Romance)
-- ============================================================================

pages :: Story -> [Page]
pages Prologue =
  [ Page "語り" "アルカディア大陸――中央を支配する『ヴァルハリア帝国』と、西の辺境自由都市群。"
                "帝国は古代遺跡『蒼鐘』からエーテルを吸い上げる『大鐘計画』で繁栄を謳歌していた。"
  , Page "語り" "だがその裏で、エーテルを奪われた辺境の村々は大地ごと灰に変わる『灰化現象』に蝕まれ、"
                "異議を唱えた町は帝国軍によって容赦なく封鎖・粛清される厳しい時代が続いていた。"
  , Page "語り" "元・辺境騎士団の剣士レン（24）と、幼馴染のミズキ（23）。"
                "二人は西の港町・灰鐘自由市で何でも屋《銀星堂》を営みながら、したたかに生きていた――。"
  ]
pages AshbellIntro =
  [ Page "ミズキ" "「レン、今日の夕食は港で安く買えた白身魚のシチューよ。ほら、依頼書ばっか見てないで食べて」"
                  "「あんた昔から集中すると食事抜くんだから。体調崩しても知らないわよ？」"
  , Page "レン"   "「悪い悪い。相変わらず美味いな、ミズキの飯は。……伊達に長い付き合いじゃない、見抜かれてるか」"
                  "その時、店の扉が勢いよく開き、息を切らしたひとりの少女が飛び込んできた。"
  , Page "セレス" "「お願いします！ あなたがたが腕利きの何でも屋《銀星堂》ですね！？」"
                  "「私を北と東と南の『蒼鐘』まで護衛してほしいんです！ 帝国の追手がすぐそこまで……！」"
  , Page "レン"   "「……おいおい、帝国軍に追われてるってのか。そいつは街の何でも屋にゃ荷が重い話だな」"
                  "レンは冷静に少女の震える手と、その奥にある必死な瞳を見据えた。"
  , Page "セレス" "「このままだと、帝国が三つの蒼鐘を暴走させて辺境の町ごとエーテルを吸い尽くします！"
                  "　誰も助けてくれないなら、私ひとりでも行くつもりでした……！」"
  , Page "ミズキ" "「……はぁ。レン、もう顔に書いてあるわよ。『放っておけない』って」"
                  "「いいわよセレスちゃん、その依頼引き受ける。……ただし、勝手な無茶は禁止だからね！」"
  , Page "レン"   "「よし、決まりだ。セレス、お前の命は俺たちが預かる。……まずは街の鍛冶屋でリゼに挨拶して、準備を整えよう」"
                  "【『T』でテイルズ風スキット、『Q』で世界地図、『C/Tab』でパーティ入れ替え＆陣形変更！】"
  ]
pages InnStory =
  [ Page "宿屋の女将" "「お疲れさま！ 温かい食事と寝床を用意してあるよ。ゆっくり休んでおいき」"
                      "パーティ全員が休息し、旅の記録がセーブされた！"
  ]
pages (NpcStory AshbellTown) =
  [ Page "酒場のマスター" "「帝国の大鐘計画……もう北の翠霧も東のガルヴァも、南のソラリスも軍の封鎖が始まってる」"
                          "「だが、各地には帝国に反発する腕利きがいるはずだ。仲間を集めりゃ道は開けるぜ」"
  , Page "レン" "「助かるよ、マスター。……いいか、どの国から回っても構わない。世界地図(Q)で動きを見よう」"
                "（街の鍛冶屋でリゼに話しかけると仲間に加わり、鍛造もできる！）"
  ]
pages (NpcStory AshbellLevee) =
  [ Page "避難民の老人" "「わしらの村は帝国の蒼鐘が鳴った翌朝、畑ごと灰になっちまった……」"
                        "「あんたら、頼む……どうかあの忌まわしい鐘を止めてくれ……！」"
  , Page "レン" "「……わかった。綺麗事だけで済む相手じゃないが、必ずケリをつけてやる」"
                "（レンの静かな決意に、ミズキがそっと彼の手を握った）"
  ]
pages (NpcStory MistriaPier) =
  [ Page "翠霧の漁師" "「帝国軍の検問が厳しくて舟も出せねえ。しかも高原の奥に『潮呑みの主』まで現れやがって……」"
                      "「桟橋にいる銀髪の兄ちゃん、どうも帝国から抜けてきた凄腕らしいぜ」"
  ]
pages (NpcStory GalvaMarket) =
  [ Page "ガルヴァの職人" "「大水門の鉄衛機兵のせいで、町の運河が死んじまった！ 抗議した仲間も連行されたんだ……」"
                          "「ガルドの旦那と海賊のバルガスが市場で話してたぜ。あんたらも力を合わせてくれ！」"
  ]
pages (NpcStory SolarisCity) =
  [ Page "ソラリスの衛兵" "「学術院のフィオナ様が、帝国の『大鐘計画』の危険性を訴えて軍に目をつけられています」"
                          "「どうかフィオナ様と力を合わせ、星鐘回廊の暴走を止めてください！」"
  ]
pages (NpcStory _) =
  [ Page "旅人" "「三つの暴走蒼鐘を止めれば、大内海の『深淵の七鐘聖域』へ渡れるという話だ……」"
                "「C/Tabメニューで8人の仲間から最適な4人を選んで戦うといいぞ！」"
  ]
pages (RecruitHero Lize) =
  [ Page "リゼ"   "「おっ、レンにミズキ姉さん！ 帝国と一戦交えるって本当かよ！？」"
                  "灰鐘鍛冶屋の紅外套の娘・リゼが大槌を肩に担いで駆け寄ってきた。"
  , Page "リゼ"   "「うちの親父も帝国の徴収令で苦労してんだ。あたしも連れてけ！ 大槌と手斧で鉄の塊ごとぶっ叩いてやる！」"
                  "【リゼが仲間に加わった！（4人目） 鍛冶師の大槌と手斧の豪快なアタッカー！】"
  ]
pages (RecruitHero Kain) =
  [ Page "カイン" "「……止まれ。その星詠みの娘、帝国の指名手配犯だな」"
                  "霧の桟橋から銀髪の男・カインが双短剣を構えて現れた。だが、その刃先はすぐ地面へ下がる。"
  , Page "カイン" "「安心しろ、俺は昨日付で帝国情報部を抜けた。……辺境の村を実験台に焼き払う連中には付き合えん」"
                  "「あんたが元騎士のレンか。面白い、その反逆の旅に俺の双剣も乗せてやろう」"
  , Page "レン"   "「元・帝国情報部か。……背中を刺さないなら歓迎するぜ、カイン」"
                  "【カインが仲間に加わった！（5人目） C/Tabの『編成』でいつでも戦闘メンバーと入れ替え可能！】"
  ]
pages (RecruitHero Gald) =
  [ Page "ガルド" "「おう、レンじゃねえか！ 騎士団を辞めて何でも屋をやってるって聞いてたが、元気そうだな！」"
                  "沈み市場の石段で、歴戦の槍使いガルドが頼もしく笑った。"
  , Page "ガルド" "「ガルヴァの大水門が帝国の鉄衛に占拠されちまった。昔みたいに、また俺の槍とあんたの剣を並べようぜ！」"
                  "【ガルドが仲間に加わった！ 銛槍と大刀、鉄壁の盾を使いこなす歴戦の戦士！】"
  ]
pages (RecruitHero Vargas) =
  [ Page "バルガス" "「ガハハ！ お前らが噂の《銀星堂》か！ 俺は自由海賊団の頭領バルガスだ！」"
                    "「帝国の海上封鎖が鬱陶しくてな。深淵聖域への海路をこじ開けるなら、俺の大斧も貸してやるぜ！」"
  , Page "ミズキ"   "「海賊の頭領まで仲間に……どんどん賑やかになっていくわね」"
                    "【バルガスが仲間に加わった！ 大斧・大剣・剛槍を振るう超高火力アタッカー！】"
  ]
pages (RecruitHero Fiona) =
  [ Page "フィオナ" "「あなたがたが、各地の蒼鐘を止めている《銀星堂》の方々ですね。私は学術院のフィオナ」"
                    "銀髪に眼鏡のクールな魔導士が、手元の星図を閉じて静かに微笑んだ。"
  , Page "フィオナ" "「帝国の大鐘計画は、辺境の命を犠牲にして帝都だけを延命する歪んだ機構です。"
                    "　私も同行します。水術と太陽術の知識で、必ずこの計画を終わらせましょう」"
  , Page "語り"     "【フィオナが仲間に加わった！ 水術・太陽術を操る知性派魔導士！】"
                    "（C/Tabメニューの『パーティ編成』から、8人の仲間を自由に4名へ入れ替えられます！）"
  ]
pages (RecruitHero _) = [ Page "仲間" "新たな仲間がパーティに加わった！" "" ]
pages (LampStory _) =
  [ Page "導灯の点火" "街道の導灯に火を移した！ 灰化に怯える旅人たちの道標になるだろう。"
                      "【旅の記録がセーブされ、30 クラウンを発見した！】"
  ]
pages (RelicStory _) =
  [ Page "古の星核片" "遺跡の隅から澄んだエーテルを宿す星核片を見つけた！"
                      "【パーティ全員の最大HPが＋１５上昇した！】"
  ]
pages (BeforeBoss 1) =
  [ Page "潮呑みの主" "暴走する第一の蒼鐘のエーテルを吸い込んだ河神『潮呑みの主』が、濃霧を裂いて咆哮した！"
                      "「……鐘ノ音ニ、呑マレヨ……！」"
  , Page "レン" "「こいつを鎮めて鐘を止める。――全員、抜刀しろ！ 強打の予兆は連携で叩き潰すぞ！」"
                "第一の蒼鐘を巡る決戦が始まる！"
  ]
pages (AfterBoss 1) =
  [ Page "語り" "潮呑みの主が静まり、暴走していた『第一の蒼鐘』が沈黙した！"
                "翠霧の公国を覆っていた灰混じりの濃霧が晴れ、澄んだ青空が戻っていく。"
  , Page "ミズキ" "「よかった……これで翠霧の村々も灰化から救われるわね」"
                  "【第一の蒼鐘を停止！ 報酬 160 クラウン獲得！】"
  ]
pages (BeforeBoss 2) =
  [ Page "帝国鉄衛機兵" "ガルヴァ大水門を占拠していた帝国の重装甲機兵が、赤いセンサーを光らせて立ち塞がった！"
                        "「反逆分子ヲ確認。排除ヲ開始スル」"
  , Page "レン" "「……帝国らしい冷たい挨拶だな。ガルド、みんな、一気に鉄屑にしてやるぞ！」"
                "第二の蒼鐘を巡る決戦が始まる！"
  ]
pages (AfterBoss 2) =
  [ Page "語り" "帝国鉄衛機兵が爆散し、ガルヴァ大水門の『第二の蒼鐘』が停止した！"
                "強制徴用されていた職人たちが解放され、運河に歓声が響き渡る！"
  , Page "ガルド" "「見事なもんだレン！ これでガルヴァも息を吹き返すぜ！」"
                  "【第二の蒼鐘を停止！ 報酬 200 クラウン獲得！】"
  ]
pages (BeforeBoss 3) =
  [ Page "星鐘の鎖霊群" "星鐘回廊の最奥で、帝国が強制励起させた三体の鎖霊が第三の蒼鐘を守っていた！"
                        "蒼白い霊炎が石柱を舐め、空間が歪む。"
  , Page "セレス" "「もう、誰にも利用させない！ レンさん、ミズキさん、みんな――行きます！」"
                  "第三の蒼鐘を巡る決戦が始まる！"
  ]
pages (AfterBoss 3) =
  [ Page "語り" "鎖霊たちが浄化され、ソラリスの『第三の蒼鐘』が静かに停止した！"
                "白砂のオアシスに穏やかな星明かりが戻ってくる。"
  , Page "フィオナ" "「これで三つの供給鐘が止まりました。残るは中央の制御中枢――『深淵の七鐘聖域』のみです」"
                    "【第三の蒼鐘を停止！ 報酬 220 クラウン獲得！】"
  ]
pages SanctumUnlock =
  [ Page "語り" "北・東・南の三つの蒼鐘が停止したことで、大内海の中央を覆っていた帝国結界が砕け散った！"
                "『深淵の七鐘聖域』への海路が開かれる！"
  , Page "レン" "「……いよいよ大詰めだな。帝国の連中がどんな大義を語ろうと、辺境の命を踏み台にする計画はここで終わらせる」"
                "【世界地図(Q)に『深淵の七鐘聖域』が解放された！ C/Tabで最強の4名を編成しよう！】"
  ]
pages (BeforeBoss 9) =
  [ Page "帝国重装審問官" "深淵の七鐘聖域――巨大な制御鐘の下で、ヴァルハリア帝国の最高審問官が立ち塞がった。"
                          "「愚かな辺境の民め。少数の犠牲で百万の帝都を救うのが統治の理だ！」"
  , Page "レン" "「……あんたらの『理』とやらで、どれだけ多くの笑顔が灰になったか知ってるか」"
                "「誰かを踏み台にして成り立つ繁栄なんざ、俺がここで叩き斬ってやる。――行くぞ、みんな！」"
  , Page "ミズキ" "「ええ、レン！ 私たちの手で、新しい明日を掴み取りましょう！」"
                  "最終決戦――帝国重装審問官＆星鐘の鎖霊との死闘が始まる！"
  ]
pages (BeforeBoss _) = [ Page "強敵" "強敵が立ち塞がった！" "武器を構えろ！" ]
pages (AfterBoss _) = pages Epilogue
pages Epilogue =
  [ Page "語り" "激闘の末、帝国重装審問官は崩れ落ち、暴走していた深淵の大鐘は完全に停止した。"
                "大内海を覆っていた灰潮の暗雲が割れ、四つの国すべてに澄み渡る朝日が降り注ぐ。"
  , Page "セレス" "「終わりましたね……！ レンさん、ミズキさん、みんなのおかげで、もう誰も灰化に怯えずに済みます！」"
                  "ガルド、リゼ、カイン、フィオナ、バルガスもそれぞれの想いを胸に微笑み合った。"
  , Page "ミズキ" "「……ねえ、レン。これでやっと、灰鐘の《銀星堂》に帰れるわね」"
                  "「ほら、星降る夜に約束したこと……覚えてる？」"
  , Page "レン"   "「ああ、忘れるわけないだろ。……ずっと腐れ縁だの幼馴染だの言って誤魔化してきたけどな」"
                  "「ミズキ。これからも俺の隣にいてくれ。――相棒としてじゃなくて、俺のたったひとりの大切な人として」"
  , Page "ミズキ" "「……っ！ もう、レンのくせに急に真っ直ぐすぎるんだから……！」"
                  "（顔を真っ赤にしてこめかみを弄りながらも、ミズキは幸せそうにレンの手を強く握り返した）"
  , Page "ミズキ" "「……うん。私の方こそ、ずっと大好きだったよ、レン。これからもずっと、一緒だからね」"
                  "こうして、何でも屋《銀星堂》と8人の仲間たちの物語は、温かな光の中で新たな一歩を踏み出した――。"
  ]

-- ============================================================================
-- WORLD ENTITIES (8 Heroes Recruitable Across 4 Nations!)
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
    [ Npc AshbellTown 14 460  334 "渡し守の宿（全回復）" NpcInn
    , Npc AshbellTown 14 820  334 "灰鐘鍛冶屋（武器強化）" NpcShop
    , Npc AshbellTown 14 1280 342 "酒場のマスター" (NpcTalk (NpcStory AshbellTown))
    ] ++ [ Npc AshbellTown 4 1020 358 "鍛冶娘リゼ" (NpcTalk (RecruitHero Lize)) | Lize `notElem` party r ]
  AshbellLevee ->
    [ Npc AshbellLevee 14 300 326 "避難民の老人" (NpcTalk (NpcStory AshbellLevee)) ]
  MistriaPier ->
    [ Npc MistriaPier 14 420 334 "翠霧の宿（全回復）" NpcInn
    , Npc MistriaPier 14 1140 340 "翠霧の漁師" (NpcTalk (NpcStory MistriaPier))
    ] ++ [ Npc MistriaPier 5 760 356 "元諜報員カイン" (NpcTalk (RecruitHero Kain)) | Kain `notElem` party r ]
  GalvaMarket ->
    [ Npc GalvaMarket 14 440 334 "ガルヴァ鍛冶屋（武器強化）" NpcShop
    , Npc GalvaMarket 14 1120 342 "ガルヴァの職人" (NpcTalk (NpcStory GalvaMarket))
    ] ++ [ Npc GalvaMarket 3 780 358 "老槍ガルド" (NpcTalk (RecruitHero Gald)) | Gald `notElem` party r ]
      ++ [ Npc GalvaMarket 7 1360 358 "海賊バルガス" (NpcTalk (RecruitHero Vargas)) | Vargas `notElem` party r ]
  SolarisCity ->
    [ Npc SolarisCity 14 420 334 "オアシス宿（全回復）" NpcInn
    , Npc SolarisCity 14 840 334 "太陽の鍛冶工房（武器強化）" NpcShop
    , Npc SolarisCity 14 1280 340 "ソラリスの衛兵" (NpcTalk (NpcStory SolarisCity))
    ] ++ [ Npc SolarisCity 6 640 358 "魔導士フィオナ" (NpcTalk (RecruitHero Fiona)) | Fiona `notElem` party r ]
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
    , Symbol 1  3 1560 365 True
    ]
  GalvaGate ->
    [ Symbol 14 5 (560 + swing 90 30)  (365 + swing 28 50) False
    , Symbol 15 1 (1020 + swing 95 80) (380 + swing 26 20) False
    , Symbol 2  4 1560 365 True
    ]
  SolarisCloister ->
    [ Symbol 16 5 (580 + swing 90 10)  (365 + swing 30 60) False
    , Symbol 17 0 (1060 + swing 90 95) (378 + swing 28 30) False
    , Symbol 3  5 1560 365 True
    ]
  AbyssalSanctum ->
    [ Symbol 18 5 (740 + swing 85 45)  (368 + swing 26 80) False
    , Symbol 9  2 1520 365 True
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
    1  -> Encounter bSc "翠霧の高原  ／  蒼鐘ボス"   True  [3, 0]    160
    2  -> Encounter bSc "ガルヴァ大水門 ／ 蒼鐘ボス" True  [4, 5]    200
    3  -> Encounter bSc "星鐘回廊  ／  蒼鐘ボス"     True  [5, 5, 5] 220
    9  -> Encounter bSc "深淵の七鐘聖域 ／ 最終決戦" True  [5, 2, 5] 500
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
shopTierName 0 = "初期武具（旅装）"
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

swapList :: Int -> Int -> [a] -> [a]
swapList i j xs
  | i == j || i < 0 || j < 0 || i >= length xs || j >= length xs = xs
  | otherwise =
      let ai = xs !! i; aj = xs !! j
          set k v ys = take k ys ++ [v] ++ drop (k + 1) ys
      in set j ai (set i aj xs)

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
          AshbellTown | null (beaten (route w)) && length (visited (route w)) == 1 ->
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

  Menu tab sel mSwap
    | cancel || toggleMenu -> w { phase = Walk }
    | has pressed 4 || has pressed 8 -> w { phase = Menu (1 - tab) 0 Nothing }
    | has pressed 1 ->
        let lim = if tab == 0 then 4 else max 1 (length (party (route w)))
        in w { phase = Menu tab ((sel - 1) `mod` lim) mSwap }
    | has pressed 2 ->
        let lim = if tab == 0 then 4 else max 1 (length (party (route w)))
        in w { phase = Menu tab ((sel + 1) `mod` lim) mSwap }
    | ok && tab == 0 ->
        let forms = [FerryLine, BelfryWall, ReverseSpear, AzureDragon]
            r' = (route w) { formation = forms !! (sel `mod` 4) }
        in asCheckpoint r' w { phase = Menu 0 sel Nothing }
    | ok && tab == 1 ->
        case mSwap of
          Nothing -> w { phase = Menu 1 sel (Just sel) }
          Just a  ->
            let r = route w
                r' = r { party = swapList a sel (party r) }
            in asCheckpoint r' w { phase = Menu 1 sel Nothing }
    | otherwise -> w

  Talk story n
    | not ok -> w
    | n + 1 < length (pages story) -> w { phase = Talk story (n + 1) }
    | otherwise -> finishStory story w

  Skit sid idx
    | cancel ->
        let r' = (route w) { seenSkits = nub (sid : seenSkits (route w)) }
        in asCheckpoint r' w { phase = Walk }
    | not ok -> w
    | otherwise ->
        case find ((== sid) . skId) allSkits of
          Just sk | idx + 1 < length (skLines sk) -> w { phase = Skit sid (idx + 1) }
          _ -> let r' = (route w) { seenSkits = nub (sid : seenSkits (route w)) }
               in asCheckpoint r' w { phase = Walk }

  Walk
    | openSkit, Just sk <- availableSkit (route w) ->
        w { phase = Skit (skId sk) 0 }
    | openMap -> w { phase = WorldMap (currentMapIdx (place (route w))) }
    | toggleMenu ->
        let fIx = case formation (route w) of
              FerryLine -> 0; BelfryWall -> 1; ReverseSpear -> 2; AzureDragon -> 3
        in w { phase = Menu 0 fIx Nothing }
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
    openSkit   = has pressed 1024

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
    RecruitHero h  -> asCheckpoint (r { party = nub (party r ++ [h]) }) w { phase = Walk }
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
      b = newBattle enc (take 4 (party r)) (formation r) (learned r) (hpBonusFor r) (weaponTier r)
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
  | loc == AshbellTown && Lize `notElem` party r && nearPoint r (1020, 358) 54 =
      moved { phase = Talk (RecruitHero Lize) 0 }
  | loc == MistriaPier && Kain `notElem` party r && nearPoint r (760, 356) 54 =
      moved { phase = Talk (RecruitHero Kain) 0 }
  | loc == GalvaMarket && Gald `notElem` party r && nearPoint r (780, 358) 54 =
      moved { phase = Talk (RecruitHero Gald) 0 }
  | loc == GalvaMarket && Vargas `notElem` party r && nearPoint r (1360, 358) 54 =
      moved { phase = Talk (RecruitHero Vargas) 0 }
  | loc == SolarisCity && Fiona `notElem` party r && nearPoint r (640, 358) 54 =
      moved { phase = Talk (RecruitHero Fiona) 0 }
  -- East / West Area Transitions or World Map exit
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
