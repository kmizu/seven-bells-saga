module Journey where

import Battle
  ( Battle, Encounter(..), Formation(..), HeroId(..), Move(..)
  , learnedMoves, newBattle, outcome, tickBattle
  )
import Data.Bits ((.&.))
import Data.List (find, nub)
import MapData
  ( MapId(..), WarpPoint(..), isWalkable, mapBiomeBattleScene
  , mapDims, mapWarps, tileAt, tileSize
  )

type Place = MapId

data Route = Route
  { place        :: Place
  , px           :: Int
  , py           :: Int
  , party        :: [HeroId]     -- First 4 = Active Battle Party, Rest = Reserve (up to 8)
  , formation    :: Formation
  , learned      :: [Move]
  , beaten       :: [Int]
  , bells        :: [Int]        -- 1=Mistria, 2=Galva, 3=Solaris
  , relics       :: [Int]        -- Collected overworld relic IDs
  , visited      :: [Place]
  , seenSkits    :: [Int]        -- IDs of watched Tales-style Skits
  , crowns       :: Int
  , weaponTier   :: Int          -- 0..3 blacksmith upgrade tier
  } deriving (Eq, Read, Show)

data Story
  = Prologue
  | AshbellIntro
  | NpcStory Place
  | TownChat Int
  | InnStory
  | RelicStory Int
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
  , skCast    :: [HeroId]
  , skCond    :: Route -> Bool
  , skLines   :: [SkitLine]
  }

data Phase
  = Title
  | Chapter Place Int
  | WorldMap Int
  | Walk
  | Shop Int
  | Menu Int Int (Maybe Int)
  | Talk Story Int
  | Skit Int Int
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
  , npcActor :: Int   -- 0..7=Heroes, 14..21=Town NPCs (Inn/Smith/Tavern/Guard/Fisher/Artisan/Girl/Elder)
  , npcX     :: Int
  , npcY     :: Int
  , npcName  :: String
  , npcKind  :: NpcKind
  }

data MapNode = MapNode
  { mnPlace  :: Place
  , mnDestTX :: Int
  , mnDestTY :: Int
  , mnNation :: String
  , mnTitle  :: String
  , mnDesc   :: String
  , mnX      :: Int
  , mnY      :: Int
  , mnNeed3  :: Bool
  }

tileCenter :: Int -> Int -> (Int, Int)
tileCenter tx ty = (tx * tileSize + tileSize `div` 2, ty * tileSize + 36)

worldNodes :: [MapNode]
worldNodes =
  [ MapNode MapAshbell   15 18 "西：灰鐘自由市"       "灰鐘自由市"         "何でも屋《銀星堂》・宿屋・鍛冶屋・リゼ。"         236 248 False
  , MapNode MapMistria   15 18 "北：翠霧の公国"       "翠霧の街ミストリア" "霧と運河の街。元諜報員カインと北の蒼鐘遺跡。"     540 126 False
  , MapNode MapGalva     15 18 "東：鉄鎖国ガルヴァ"   "城塞都市ガルヴァ"   "鋼鉄と鍛冶の街。老槍ガルド＆海賊バルガス。"       758 212 False
  , MapNode MapSolaris   15 18 "南：学術都市ソラリス" "白砂の都ソラリス"   "オアシスと星見の都。銀髪魔導士フィオナ。"         544 412 False
  , MapNode MapOverworld 24 20 "中央：蒼海の大渦"     "深淵の七鐘聖域"     "三つの蒼鐘を停止すると架かる光の橋の先の決戦地。" 486 262 True
  ]

initialRoute :: Route
initialRoute =
  let (sx0, sy0) = tileCenter 6 8
  in Route
      { place      = MapAshbell
      , px         = sx0
      , py         = sy0
      , party      = [Ren, Mizuki, Celes]
      , formation  = FerryLine
      , learned    = []
      , beaten     = []
      , bells      = []
      , relics     = []
      , visited    = [MapAshbell]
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
placeInfo MapAshbell   = ("灰鐘自由市",       "灰鐘自由市",           "何でも屋《銀星堂》と港の街並み",   1)
placeInfo MapMistria   = ("翠霧の公国",       "翠霧の街ミストリア",   "運河と霧の港町・離反者カイン",     3)
placeInfo MapGalva     = ("鉄鎖国ガルヴァ",   "城塞都市ガルヴァ",     "鍛冶と大水門の街・ガルド＆バルガス",5)
placeInfo MapSolaris   = ("学術都市ソラリス", "白砂の都ソラリス",     "オアシスと星見の街・フィオナ",     6)
placeInfo MapOverworld = ("アルカディア大陸", "広域フィールド",       "草原・森・渓谷・砂漠を巡る冒険",   2)

isTown :: Place -> Bool
isTown p = p /= MapOverworld

sanctumOpen :: Route -> Bool
sanctumOpen r = all (`elem` bells r) [1, 2, 3]

objectiveText :: Route -> String
objectiveText r
  | sanctumOpen r =
      "三つの蒼鐘を停止！ フィールド中央の光の橋から『深淵の七鐘聖域』へ！"
  | place r == MapAshbell && Lize `notElem` party r =
      "街を探索して鍛冶屋のリゼと話し、南門から草原フィールドへ出よう！"
  | otherwise =
      "広域フィールドと四国を巡り、三つの蒼鐘を停止せよ（" ++ show (length (bells r)) ++ " / 3）"

synopsisText :: Route -> [String]
synopsisText r =
  [ "ヴァルハリア帝国の『大鐘計画』により辺境の村々が灰化する中、何でも屋《銀星堂》の"
  , "レン(24)と幼馴染ミズキ(23)は追われる少女セレスの依頼を受け、四国を巡る旅に出た。"
  , "街の南門から広大な草原・森・砂漠のフィールドへ出て、8人の仲間と帝国へ抗え！"
  , "【記録】 仲間 " ++ show (length (party r)) ++ "/8名   停止した蒼鐘 " ++ show (length (bells r)) ++ "/3   所持金 " ++ show (crowns r) ++ "C"
  ]

-- ============================================================================
-- TALES-STYLE SKITS
-- ============================================================================

allSkits :: [SkitDef]
allSkits =
  [ SkitDef 0 "幼馴染の距離感" [Ren, Mizuki, Celes] (\r -> place r == MapAshbell)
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
  , SkitDef 2 "広い草原へ" [Ren, Mizuki, Celes] (\r -> place r == MapOverworld)
      [ SkitLine Celes  "「わあ……街を出ると、こんなに広い草原と街道が続いてるんですね！」"
                        "「北が翠霧の森、東がガルヴァの渓谷、南がソラリスの砂漠……！」"
      , SkitLine Ren    "「ああ。魔物もあちこちうろついてるから油断するなよ。いざとなったら『Q』の世界地図でも移動できる」"
                        "「まずは街道沿いに進んで、各地の仲間と合流しよう」"
      , SkitLine Mizuki "「無理して怪我したら、すぐ街の宿屋に戻って休むのよ？ ちゃんと回復してから行きましょ」"
                        "（しっかり者のミズキに、セレスも元気に頷いた）"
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
-- STORY DIALOGUE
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
                  "その時、《銀星堂》の扉が勢いよく開き、息を切らしたひとりの少女が飛び込んできた。"
  , Page "セレス" "「お願いします！ あなたがたが腕利きの何でも屋《銀星堂》ですね！？」"
                  "「私を北・東・南の『蒼鐘遺跡』まで護衛してほしいんです！ 帝国の追手がすぐそこまで……！」"
  , Page "レン"   "「……おいおい、帝国軍に追われてるってのか。そいつは街の何でも屋にゃ荷が重い話だな」"
                  "レンは冷静に少女の震える手と、その奥にある必死な瞳を見据えた。"
  , Page "セレス" "「このままだと、帝国が三つの蒼鐘を暴走させて辺境の町ごとエーテルを吸い尽くします！"
                  "　誰も助けてくれないなら、私ひとりでも行くつもりでした……！」"
  , Page "ミズキ" "「……はぁ。レン、もう顔に書いてあるわよ。『放っておけない』って」"
                  "「いいわよセレスちゃん、その依頼引き受ける。……ただし、勝手な無茶は禁止だからね！」"
  , Page "レン"   "「よし、決まりだ。まずは街を回って鍛冶屋のリゼに声をかけ、南門から草原フィールドへ出よう」"
                  "【上下左右に自由に街を探索！ 『T』でスキット、『C/Tab』で8人編成、『Q』で世界地図！】"
  ]
pages InnStory =
  [ Page "宿屋の女将" "「お疲れさま！ 温かい食事と寝床を用意してあるよ。ゆっくり休んでおいき」"
                      "パーティ全員が休息し、旅の記録がセーブされた！"
  ]
pages (NpcStory MapAshbell) =
  [ Page "酒場のマスター" "「南門を出れば広い草原と街道が広がってる。北がミストリア、東がガルヴァ、南がソラリスだ」"
                          "「各地の蒼鐘遺跡で帝国の暴走を止めりゃ、中央の湖に『深淵の七鐘聖域』への橋が架かるはずだぜ」"
  ]
pages (NpcStory MapMistria) =
  [ Page "翠霧の漁師" "「街を出て東の高原遺跡に『第一の蒼鐘』があるんだが、潮呑みの主が暴れてて近づけねえ！」"
                      "「広場の銀髪の兄ちゃん（カイン）、どうも帝国を抜けてきた凄腕らしいぜ」"
  ]
pages (NpcStory MapGalva) =
  [ Page "ガルヴァの職人" "「街を出て北東の岩山遺跡に『第二の蒼鐘』があるが、帝国の鉄衛機兵に占拠されちまった！」"
                          "「広場のガルドと桟橋の海賊バルガスにも声をかけてやってくれ！」"
  ]
pages (NpcStory MapSolaris) =
  [ Page "ソラリスの衛兵" "「砂漠を東へ進んだ星鐘遺跡に『第三の蒼鐘』があります」"
                          "「学術院のフィオナ様と力を合わせ、帝国の暴走を止めてください！」"
  ]
pages (NpcStory _) =
  [ Page "旅人" "「広い草原や砂漠には魔物がうろついている。強くなったら街の鍛冶屋で武具を鍛えるといいぞ！」" "" ]
pages (TownChat 1) =
  [ Page "パン屋の町娘" "「あら、銀星堂のレンさんにミズキさん！ 焼きたての黒パン、旅のお供にどう？」"
                        "「最近は帝国の検問が厳しくて、港の船も減っちゃったのよ……気をつけて行ってきてね！」"
  ]
pages (TownChat 2) =
  [ Page "南門の衛兵" "「この先、南門を出ればアルカディアの草原街道だ。魔物も増えてるから油断するなよ」"
                      "「迷ったら『Q』で世界地図を開けば、各地の街と蒼鐘遺跡の位置が一目でわかるぜ」"
  ]
pages (TownChat 3) =
  [ Page "港町の長老" "「古の七鐘は本来、大地のエーテルを穏やかに循環させるための祈りの器じゃった」"
                      "「それを兵器に転用するなど、帝国も人の分を忘れおったか……」"
  ]
pages (TownChat 4) =
  [ Page "霧町の町娘" "「ミストリアの霧って、蒼鐘が静かな日はすごく透き通って綺麗なのよ」"
                      "「でも最近は湖の方から低い鐘の唸りが響いてきて、みんな少し怖がってるの」"
  ]
pages (TownChat 5) =
  [ Page "礼拝堂の長老" "「水鏡の術は、傷を癒やすだけでなく心の乱れを鎮める力がある」"
                        "「お連れのお嬢さん、いい灯（ともしび）を持っておるな。大事になされよ」"
  ]
pages (TownChat 6) =
  [ Page "鉄門の衛兵" "「ガルヴァの鍛冶場では、帝国の徴収に逆らって腕のいい職人が何人も連れて行かれた」"
                      "「あんたらが遺跡の鉄衛機兵を止めてくれるってんなら、俺も陰ながら応援するぜ」"
  ]
pages (TownChat 7) =
  [ Page "市場の行商娘" "「ねえねえ、バトル中に武器を『←/→』で切り替えると、技を閃きやすくなるって知ってた？」"
                        "「仲間が4人を超えても『C』キーでいつでも入れ替えられるから、いろんな編成を試してみてね！」"
  ]
pages (TownChat 8) =
  [ Page "星見の長老" "「三つの蒼鐘がすべて鎮まれば、中央の蒼海より深淵の聖域へ至る光の橋が蘇る」"
                      "「星詠みの巫女よ……そなたの旅路に、古の星の導きがあらんことを」"
  ]
pages (TownChat 9) =
  [ Page "オアシスの町娘" "「ソラリスの夜風は涼しくて気持ちいいでしょ？ 旅の疲れが溜まったら宿で休んでいってね」"
                          "「あ、ときどき『T』キーで仲間とおしゃべり（スキット）すると、意外な本音が聞けるかもよ！」"
  ]
pages (TownChat _) =
  [ Page "町人" "「気をつけて旅を続けてくれよな！」" "" ]
pages (RecruitHero Lize) =
  [ Page "リゼ"   "「おっ、レンにミズキ姉さん！ 帝国と一戦交えるって本当かよ！？」"
                  "灰鐘鍛冶屋の紅外套の娘・リゼが大槌を肩に担いで駆け寄ってきた。"
  , Page "リゼ"   "「うちの親父も帝国の徴収令で苦労してんだ。あたしも連れてけ！ 大槌と手斧でぶっ叩いてやる！」"
                  "【リゼが仲間に加わった！（4人目） 南門から草原フィールドへ出よう！】"
  ]
pages (RecruitHero Kain) =
  [ Page "カイン" "「……止まれ。その星詠みの娘、帝国の指名手配犯だな」"
                  "ミストリアの広場で銀髪の男・カインが双短剣を構えた。だが、その刃先はすぐ地面へ下がる。"
  , Page "カイン" "「安心しろ、俺は昨日付で帝国情報部を抜けた。……辺境の村を実験台に焼き払う連中には付き合えん」"
                  "「あんたが元騎士のレンか。面白い、その反逆の旅に俺の双剣も乗せてやろう」"
  , Page "レン"   "「元・帝国情報部か。……背中を刺さないなら歓迎するぜ、カイン」"
                  "【カインが仲間に加わった！ C/Tabの『パーティ編成』でいつでも4名と入れ替え可能！】"
  ]
pages (RecruitHero Gald) =
  [ Page "ガルド" "「おう、レンじゃねえか！ 騎士団を辞めて何でも屋をやってるって聞いてたが、元気そうだな！」"
                  "ガルヴァの石畳広場で、歴戦の槍使いガルドが頼もしく笑った。"
  , Page "ガルド" "「ガルヴァの蒼鐘が帝国の鉄衛に占拠されちまった。昔みたいに、また俺の槍とあんたの剣を並べようぜ！」"
                  "【ガルドが仲間に加わった！ 銛槍と大刀、鉄壁の盾を使いこなす歴戦の戦士！】"
  ]
pages (RecruitHero Vargas) =
  [ Page "バルガス" "「ガハハ！ お前らが噂の《銀星堂》か！ 俺は自由海賊団の頭領バルガスだ！」"
                    "「帝国の海上封鎖が鬱陶しくてな。深淵聖域へ殴り込むなら、俺の大斧も貸してやるぜ！」"
  , Page "ミズキ"   "「海賊の頭領まで仲間に……どんどん賑やかになっていくわね」"
                    "【バルガスが仲間に加わった！ 大斧・大剣・剛槍を振るう超高火力アタッカー！】"
  ]
pages (RecruitHero Fiona) =
  [ Page "フィオナ" "「あなたがたが、各地の蒼鐘を止めている《銀星堂》の方々ですね。私は学術院のフィオナ」"
                    "銀髪に眼鏡のクールな魔導士が、手元の星図を閉じて静かに微笑んだ。"
  , Page "フィオナ" "「帝国の大鐘計画は、辺境の命を犠牲にして帝都だけを延命する歪んだ機構です。"
                    "　私も同行します。水術と太陽術の知識で、必ずこの計画を終わらせましょう」"
  , Page "語り"     "【フィオナが仲間に加わった！ C/Tabメニューで8名から自由に4名を編成しよう！】"
                    ""
  ]
pages (RecruitHero _) = [ Page "仲間" "新たな仲間がパーティに加わった！" "" ]
pages (RelicStory _) =
  [ Page "古の星核片" "フィールドの片隅で、澄んだエーテルを宿す星核片を見つけた！"
                      "【パーティ全員の最大HPが＋１５上昇＆ 40 クラウン獲得！】"
  ]
pages (BeforeBoss 1) =
  [ Page "潮呑みの主" "北の高原遺跡――第一の蒼鐘の前で、エーテルを吸い込んだ河神『潮呑みの主』が咆哮した！"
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
  [ Page "帝国鉄衛機兵" "東の岩山遺跡――第二の蒼鐘を守っていた帝国の重装甲機兵が、赤いセンサーを光らせた！"
                        "「反逆分子ヲ確認。排除ヲ開始スル」"
  , Page "レン" "「……帝国らしい冷たい挨拶だな。一気に鉄屑にしてやるぞ！」"
                "第二の蒼鐘を巡る決戦が始まる！"
  ]
pages (AfterBoss 2) =
  [ Page "語り" "帝国鉄衛機兵が爆散し、ガルヴァの『第二の蒼鐘』が停止した！"
                "強制徴用されていた職人たちが解放され、鉄の都に歓声が響き渡る！"
  , Page "ガルド" "「見事なもんだレン！ これでガルヴァも息を吹き返すぜ！」"
                  "【第二の蒼鐘を停止！ 報酬 200 クラウン獲得！】"
  ]
pages (BeforeBoss 3) =
  [ Page "星鐘の鎖霊群" "南の砂漠遺跡――第三の蒼鐘の周囲で、帝国が強制励起させた三体の鎖霊が立ち塞がった！"
                        "蒼白い霊炎が石柱を舐め、空間が歪む。"
  , Page "セレス" "「もう、誰にも利用させない！ レンさん、ミズキさん、みんな――行きます！」"
                  "第三の蒼鐘を巡る決戦が始まる！"
  ]
pages (AfterBoss 3) =
  [ Page "語り" "鎖霊たちが浄化され、ソラリスの『第三の蒼鐘』が静かに停止した！"
                "白砂のオアシスに穏やかな星明かりが戻ってくる。"
  , Page "フィオナ" "「これで三つの供給鐘が止まりました。残るは中央の湖に浮かぶ『深淵の七鐘聖域』のみです」"
                    "【第三の蒼鐘を停止！ 報酬 220 クラウン獲得！】"
  ]
pages SanctumUnlock =
  [ Page "語り" "三つの蒼鐘が停止したことで、フィールド中央の湖に『深淵の七鐘聖域』へ渡る光の橋が架かった！"
                "西岸の街道からそのまま歩いて島へ渡れる（世界地図『Q』からの直行も可能）！"
  , Page "レン" "「……いよいよ大詰めだな。辺境の命を踏み台にする計画は、俺たちの手でここで終わらせる」"
                "【中央の湖に光の橋が出現！ C/Tabで最強の4名を編成して乗り込もう！】"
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
-- 2D TOP-DOWN ENTITIES (Town NPCs, Overworld Relics, 2D Roaming Monsters)
-- ============================================================================

overworldRelics :: [(Int, Int, Int)]  -- (relicId, tileX, tileY)
overworldRelics =
  [ (0, 5,  32)  -- SW Grasslands hidden grove
  , (1, 15, 4)   -- Northern Pine Forest
  , (2, 49, 35)  -- Southern Golden Desert
  ]

fieldNpcs :: Route -> [Npc]
fieldNpcs r = case place r of
  MapAshbell ->
    [ mkNpc MapAshbell 14 23 7  "渡し守の宿（全回復）" NpcInn
    , mkNpc MapAshbell 15 24 16 "灰鐘鍛冶屋（武器強化）" NpcShop
    , mkNpc MapAshbell 16 6  17 "酒場のマスター" (NpcTalk (NpcStory MapAshbell))
    , mkNpc MapAshbell 20 13 12 "パン屋の町娘" (NpcTalk (TownChat 1))
    , mkNpc MapAshbell 17 18 19 "南門の衛兵" (NpcTalk (TownChat 2))
    , mkNpc MapAshbell 21 10 9  "港町の長老" (NpcTalk (TownChat 3))
    ] ++ [ mkNpc MapAshbell 4 20 15 "鍛冶娘リゼ" (NpcTalk (RecruitHero Lize)) | Lize `notElem` party r ]
  MapMistria ->
    [ mkNpc MapMistria 14 6  7  "翠霧の宿（全回復）" NpcInn
    , mkNpc MapMistria 18 23 7  "翠霧の漁師" (NpcTalk (NpcStory MapMistria))
    , mkNpc MapMistria 20 11 14 "霧町の町娘" (NpcTalk (TownChat 4))
    , mkNpc MapMistria 21 20 9  "礼拝堂の長老" (NpcTalk (TownChat 5))
    ] ++ [ mkNpc MapMistria 5 15 8 "元諜報員カイン" (NpcTalk (RecruitHero Kain)) | Kain `notElem` party r ]
  MapGalva ->
    [ mkNpc MapGalva 15 6  7  "ガルヴァ鍛冶屋（武器強化）" NpcShop
    , mkNpc MapGalva 19 6  17 "ガルヴァの職人" (NpcTalk (NpcStory MapGalva))
    , mkNpc MapGalva 17 24 8  "鉄門の衛兵" (NpcTalk (TownChat 6))
    , mkNpc MapGalva 20 12 17 "市場の行商娘" (NpcTalk (TownChat 7))
    ] ++ [ mkNpc MapGalva 3 15 9  "老槍ガルド" (NpcTalk (RecruitHero Gald)) | Gald `notElem` party r ]
      ++ [ mkNpc MapGalva 7 23 17 "海賊バルガス" (NpcTalk (RecruitHero Vargas)) | Vargas `notElem` party r ]
  MapSolaris ->
    [ mkNpc MapSolaris 14 6  7  "オアシス宿（全回復）" NpcInn
    , mkNpc MapSolaris 15 23 7  "太陽の鍛冶工房（武器強化）" NpcShop
    , mkNpc MapSolaris 17 24 18 "ソラリスの衛兵" (NpcTalk (NpcStory MapSolaris))
    , mkNpc MapSolaris 21 6  18 "星見の長老" (NpcTalk (TownChat 8))
    , mkNpc MapSolaris 20 18 8  "オアシスの町娘" (NpcTalk (TownChat 9))
    ] ++ [ mkNpc MapSolaris 6 11 18 "魔導士フィオナ" (NpcTalk (RecruitHero Fiona)) | Fiona `notElem` party r ]
  MapOverworld -> []
  where
    mkNpc pl act tx ty nm knd =
      let (nx, ny) = tileCenter tx ty
      in Npc pl act nx ny nm knd

-- 2D Roaming Monsters & Bosses across the Vast Open Overworld!
symbols :: Route -> Int -> [Symbol]
symbols r time = case place r of
  MapOverworld -> filter ((`notElem` beaten r) . ident) $
    [ roam 10 0 15 29 50 30 0     -- SW Grasslands Wolf
    , roam 11 1 6  20 40 45 55    -- West Meadow Crane
    , roam 12 0 15 9  55 25 25    -- North Bridge Wolf
    , roam 13 1 27 9  50 30 85    -- Mistria Highland Crane
    , roam 14 5 41 16 35 45 40    -- East Canyon Wisp
    , roam 15 1 43 25 45 35 110   -- SE Canyon Crane
    , roam 16 5 34 34 55 30 70    -- Solaris Desert Wisp
    , roam 17 0 22 33 45 35 15    -- West Desert Wolf
    , boss 1  3 33 6              -- Regional Boss 1: 潮呑みの主
    , boss 2  4 50 12             -- Regional Boss 2: 帝国鉄衛機兵
    , boss 3  5 44 34             -- Regional Boss 3: 星鐘の鎖霊群
    ] ++ [ boss 9 2 29 20 | sanctumOpen r ] -- Final Boss on Central Island!
  _ -> []
  where
    swing amp off =
      let n = (time + off) `mod` 260
      in amp * (abs (n - 130) - 65) `div` 65
    roam eid k tx ty ax ay off =
      let (cx, cy) = tileCenter tx ty
      in Symbol eid k (cx + swing ax off) (cy + swing ay (off + 65)) False
    boss eid k tx ty =
      let (cx, cy) = tileCenter tx ty
      in Symbol eid k cx cy True

encounterFor :: Route -> Int -> Encounter
encounterFor r eid =
  let tx = px r `div` tileSize
      ty = py r `div` tileSize
      bSc = mapBiomeBattleScene (place r) tx ty
  in case eid of
    1  -> Encounter 15 "北の高原遺跡 ／ 第一の蒼鐘"  True  [3, 0]    160
    2  -> Encounter 19 "東の大水門遺跡 ／ 第二の蒼鐘" True [4, 5]    200
    3  -> Encounter 18 "南の星鐘遺跡 ／ 第三の蒼鐘"   True [5, 5, 5] 220
    9  -> Encounter 20 "深淵の七鐘聖域 ／ 最終決戦"   True [5, 2, 5] 500
    10 -> Encounter bSc "アルカディア草原 ／ 交戦"   False [0, 0]     55
    11 -> Encounter bSc "アルカディア草原 ／ 交戦"   False [0, 1]     70
    12 -> Encounter bSc "翠霧の森 ／ 交戦"           False [0, 5]     75
    13 -> Encounter bSc "翠霧の高原 ／ 交戦"         False [1, 5]     85
    14 -> Encounter bSc "ガルヴァ渓谷 ／ 交戦"       False [5, 5]     95
    15 -> Encounter bSc "ガルヴァ渓谷 ／ 交戦"       False [1, 0, 5]  110
    16 -> Encounter bSc "ソラリス砂漠 ／ 交戦"       False [5, 1]     100
    _  -> Encounter bSc "ソラリス砂漠 ／ 交戦"       False [0, 5, 1]  115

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

nearRelic :: Route -> Maybe Int
nearRelic r
  | place r /= MapOverworld = Nothing
  | otherwise = fst3 <$> find (\(rid, tx, ty) -> rid `notElem` relics r && nearPoint r (tileCenter tx ty) 52) overworldRelics
  where fst3 (a, _, _) = a

nearNpc :: Route -> Maybe Npc
nearNpc r = find (\n -> nearPoint r (npcX n, npcY n) 64) (fieldNpcs r)

nearWarp :: Route -> Maybe WarpPoint
nearWarp r = find (\wp -> nearPoint r (tileCenter (wpX wp) (wpY wp)) (wpRadius wp)) (mapWarps (place r))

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
-- STATE MACHINE & 4-DIRECTION 2D TILE COLLISION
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
    | ok || timer >= 95 ->
        case loc of
          MapAshbell | null (beaten (route w)) && length (visited (route w)) == 1 ->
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
             else enterPlace (mnPlace node) (mnDestTX node) (mnDestTY node) w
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
        enc = encounterFor r eid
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
currentMapIdx MapAshbell   = 0
currentMapIdx MapMistria   = 1
currentMapIdx MapGalva     = 2
currentMapIdx MapSolaris   = 3
currentMapIdx MapOverworld = 4

finishStory :: Story -> World -> World
finishStory story w =
  let r = route w
  in case story of
    Prologue       -> w { phase = Chapter MapAshbell 0 }
    RecruitHero h  -> asCheckpoint (r { party = nub (party r ++ [h]) }) w { phase = Walk }
    BeforeBoss eid -> begin eid w
    AfterBoss k
      | k `elem` [1, 2, 3] && sanctumOpen r ->
          asCheckpoint r w { phase = Talk SanctumUnlock 0 }
      | otherwise -> asCheckpoint r w { phase = Walk }
    Epilogue       -> w { phase = Credits }
    _              -> asCheckpoint r w { phase = Walk }

begin :: Int -> World -> World
begin eid w =
  let r = route w
      enc = encounterFor r eid
      b = newBattle enc (take 4 (party r)) (formation r) (learned r) (hpBonusFor r) (weaponTier r)
  in w { phase = Fight eid b }

canStandAt :: Place -> Bool -> Int -> Int -> Bool
canStandAt pl sOpen x y =
  let checkPt cx cy = isWalkable (tileAt pl sOpen (cx `div` tileSize) (cy `div` tileSize))
  in checkPt (x - 10) (y - 6) && checkPt (x + 10) (y - 6)
  && checkPt (x - 10) (y + 4) && checkPt (x + 10) (y + 4)

walk :: Int -> Int -> World -> World
walk held pressed w
  | has pressed 16, Just npc <- nearNpc r = case npcKind npc of
      NpcTalk st -> w { phase = Talk st 0 }
      NpcShop    -> w { phase = Shop 0 }
      NpcInn     -> asCheckpoint r w { phase = Talk InnStory 0 }
  | has pressed 16, Just rid <- nearRelic r =
      asCheckpoint (r { relics = nub (rid : relics r), crowns = crowns r + 40 }) w { phase = Talk (RelicStory rid) 0 }
  | Just e <- collision =
      if sBoss e then moved { phase = Talk (BeforeBoss (ident e)) 0 }
      else begin (ident e) moved
  -- Auto-recruit companions when walking right up to them in towns
  | loc == MapAshbell && Lize `notElem` party r && nearPoint r (tileCenter 20 15) 48 =
      moved { phase = Talk (RecruitHero Lize) 0 }
  | loc == MapMistria && Kain `notElem` party r && nearPoint r (tileCenter 15 8) 48 =
      moved { phase = Talk (RecruitHero Kain) 0 }
  | loc == MapGalva && Gald `notElem` party r && nearPoint r (tileCenter 15 9) 48 =
      moved { phase = Talk (RecruitHero Gald) 0 }
  | loc == MapGalva && Vargas `notElem` party r && nearPoint r (tileCenter 23 17) 48 =
      moved { phase = Talk (RecruitHero Vargas) 0 }
  | loc == MapSolaris && Fiona `notElem` party r && nearPoint r (tileCenter 11 18) 48 =
      moved { phase = Talk (RecruitHero Fiona) 0 }
  -- Seamless Town Gate <-> Overworld Warp!
  | Just wp <- nearWarp (route moved) =
      enterPlace (wpDest wp) (wpDestTX wp) (wpDestTY wp) moved
  | otherwise = moved
  where
    r = route w
    loc = place r
    sOpen = sanctumOpen r
    (mw, mh) = mapDims loc
    maxX = mw * tileSize - 24
    maxY = mh * tileSize - 16
    axis pos neg = fromEnum (has held pos) - fromEnum (has held neg)
    dx = axis 8 4
    dy = axis 2 1
    isDash = has held 256
    baseSpd = if isDash then 6 else 4
    stride = if dx /= 0 && dy /= 0 then max 3 (baseSpd - 1) else baseSpd
    tryX = max 24 (min maxX (px r + dx * stride))
    tryY = max 24 (min maxY (py r + dy * stride))
    -- Axis-separated smooth sliding collision against buildings/trees/water!
    x = if canStandAt loc sOpen tryX (py r) then tryX else px r
    y = if canStandAt loc sOpen x tryY then tryY else py r
    newFace = if dx == 0 then facing w else dx
    actuallyMoved = x /= px r || y /= py r
    newTrail = if not actuallyMoved then trail w
               else take 64 ((px r, py r, newFace) : trail w)
    moved = w { route = r { px = x, py = y }
              , moving = actuallyMoved
              , dashing = actuallyMoved && isDash
              , facing = newFace
              , trail = newTrail
              }
    collision = find (\e -> abs (x - sx e) < 32 && abs (y - sy e) < 28) (symbols r (clock w))

enterPlace :: Place -> Int -> Int -> World -> World
enterPlace nextP ntx nty w =
  let r = route w
      (nx, ny) = tileCenter ntx nty
      firstVisit = nextP `notElem` visited r
      r' = r { place = nextP, px = nx, py = ny, visited = nub (nextP : visited r) }
      nextPhase = if firstVisit then Chapter nextP 0 else Walk
  in asCheckpoint r' w { phase = nextPhase, trail = [] }
