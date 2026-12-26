-- | Spoiler mode: what the country is really like, and what really happened.
module CentralBank.Web.View.Backstage (backstage) where

import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Miso (View, text)
import Miso.Html.Element qualified as H
import Miso.Html.Event qualified as HE
import Miso.Html.Property qualified as HP
import Miso.String (MisoString)

import CentralBank.Assessment
import CentralBank.Disturbance (SupplyShock (..))
import CentralBank.Economy
import CentralBank.Economy.Dynamics
  ( Flows (..)
  , Inputs (..)
  , Markets (..)
  , Opinion (..)
  , Outlook (..)
  , Quote (..)
  )
import CentralBank.Economy.Params (Doctrine (..), Params (..), baseline, opened)
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal (Authority (..), Temperament (..), moderate)
import CentralBank.Game (setup)
import CentralBank.Game qualified as Game
import CentralBank.Hindsight
import CentralBank.Report (Report (..), publish)
import CentralBank.Simulation (Scenario (..))
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Briefing (since)
import CentralBank.Web.Model (Choice, Message (..))
import CentralBank.Web.Texts (Texts)
import CentralBank.Web.View.Chart
import CentralBank.Web.View.Words

-- | The third argument is the time pointed at in the charts.
backstage
  :: Texts
  -> Choice
  -> Maybe Double
  -> Hindsight
  -> View context props model Message
backstage texts c pointedAt h =
  H.main_
    [HP.class_ "backstage"]
    $ [ H.header_
          []
          [ H.h1_ [] [text ("経済の裏側: " <> nationName texts c)]
          , H.button_ [HP.class_ "primary", HE.onClick (Peek False)] [text "閉じて戻る"]
          ]
      , H.p_ [] [text "ここには、総裁には知らされない数字も載っています。見ている間、時間は止まります。"]
      , nature world
      ]
      <> [ section
             "統計と本当の値"
             "「公表」は、そのとき画面に出ていた数字です。後から直された分は含みません。"
             (drawing (.shown.time) seen)
             [ comparison "インフレ率" (.inflation) (.flow.inflation) (0, 4)
             , comparison "失業率" (.unemployment) unemployment (2, 8)
             , comparison "GDPギャップ" (.outputGap) outputGap (-3, 3)
             ]
         | (setup (game h)).precision == Surveyed
         ]
      <> [ section
             "物価を動かしたもの"
             "この世界のインフレ率は、人々の予想、賃金と資源の費用、輸入品の値段、品不足、偶然の5つの足し算です。どれが大きいかで、効く対策が変わります。"
             (drawing (.time) actual)
             [ Chart
                 { title = "インフレ率の内訳"
                 , unit = "%"
                 , series =
                     [ line "予想" (Just . (.expectations) . forces)
                     , line "費用" (Just . (.costs) . forces)
                     , line "輸入品" (Just . (.imports) . forces)
                     , line "品不足" (Just . (.shortages) . forces)
                     ]
                 , reference = Nothing
                 , atLeast = (-1, 3)
                 }
             ]
         ]
      <> [ section
             "3人の予測者"
             "先を読む人たちが耳を傾ける予測者です。「実績」は最近の動きが続くと考え、「約束」は信頼される中央銀行が物価を目標に戻すと考え、「国債」は国債の増えすぎが物価高を招くと考えます。3人とも、これから起きる出来事は知りません。1年前の予測がよく当たった人に、聴き手が集まります。"
             (drawing (.time) actual)
             [ Chart
                 { title = "これから2年のインフレ率の予測"
                 , unit = "%"
                 , series =
                     [ line "実績" (Just . (.inputs.outlook.record.inflationAhead))
                     , line "約束" (Just . (.inputs.outlook.promise.inflationAhead))
                     , line "国債" (Just . (.inputs.outlook.debt.inflationAhead))
                     , line "実際の値" (Just . (.flow.inflation))
                     ]
                 , reference = Nothing
                 , atLeast = (0, 4)
                 }
             , Chart
                 { title = "聴き手の割合"
                 , unit = "%"
                 , series =
                     [ line "実績" (Just . (.inputs.outlook.record.audience))
                     , line "約束" (Just . (.inputs.outlook.promise.audience))
                     , line "国債" (Just . (.inputs.outlook.debt.audience))
                     ]
                 , reference = Nothing
                 , atLeast = (0, 100)
                 }
             ]
         | world.params.doctrine.foresight > 0
         ]
      <> [ section
             "誰が借りて、誰が貯めたか"
             "誰かの赤字は、必ず誰かの黒字です。政府の赤字は、いつでも家計・企業・銀行・外国の貯蓄の合計と一致します。経常収支が赤字の国では、外国の貯蓄がプラスになります。"
             (drawing (.time) actual)
             [ Chart
                 { title = "お金の収支(GDP比)"
                 , unit = "%"
                 , series =
                     [ line "政府の赤字" (Just . (.governmentDeficit) . balances)
                     , line "家計の貯蓄" (Just . (\b -> b.workers + b.owners) . balances)
                     , line "企業と銀行の貯蓄" (Just . (\b -> b.firms + b.banks) . balances)
                     , line "外国の貯蓄" (Just . (.foreigners) . balances)
                     ]
                 , reference = Nothing
                 , atLeast = (-2, 6)
                 }
             ]
         ]
      <> [ section
             "流行とバブル"
             "「実力」は、企業の利益や金利に見合う値段です。株価と地価がそこから離れるほど、弾けたときの落差が大きくなります。流行の大半は何も起こさずに終わりますが、平穏な時期に現れたものの一部はバブルの芽でした。弾ける確率は、長引くほど、利上げするほど上がります。銀行の自己資本の基準を11%より高くしておくと、始まって2年以内のバブルは静かにしぼむことがあります。"
             (drawing (.time) actual)
             ( [ Chart
                   { title = name <> "指数"
                   , unit = ""
                   , series =
                       [ line name (Just . (.price) . quote)
                       , line "実力" (Just . (.worth) . quote)
                       ]
                   , reference = Nothing
                   , atLeast = (60, 160)
                   }
               | (name, quote) <-
                   [ ("株価", (.inputs.markets.shares))
                   , ("地価", (.inputs.markets.land))
                   ]
               ]
                 <> [ Chart
                        { title = "バブルが1年以内に終わる確率"
                        , unit = "%"
                        , series =
                            [ line "弾ける" burstRisk
                            , line "静かにしぼむ" landingChance
                            ]
                        , reference = Nothing
                        , atLeast = (0, 100)
                        }
                    | any (isJust . (.inputs.markets.frenzy)) actual
                    ]
             )
         ]
      <> [ H.div_ [HP.class_ "table"] [fashions]
         | not (null (fates (game h)))
         ]
      <> [ section
             "別の政策をとっていたら"
             "同じ国、同じ出来事で、政策だけを変えてやり直した結果です。「据え置き」は前任者のまま何も変えず、「教科書どおり」は予想インフレ率と失業率を見て金利を動かし、困った銀行には融資します。教科書どおりの総裁は正確な数字を見ているので、あなたより有利です。"
             (drawing (.at) compared)
             [ alternatives "%" "インフレ率" (.flow.inflation) (0, 4)
             , alternatives "%" "失業率" unemployment (2, 8)
             , alternatives "%" "社会の安定度" (max 0 . (1 -) . unrest) (60, 100)
             , alternatives "%" "国債の信用" (max 0 . (1 -) . (.state.doubt)) (60, 100)
             ]
         , H.div_ [HP.class_ "table"] [results]
         , formulas world.params
         ]
  where
    world = (setup (game h)).scenario
    forces = priceForces world.params
    actual = truth h
    now = (NonEmpty.head actual).time
    earliest = (NonEmpty.last actual).time
    seen = NonEmpty.zipWith Seen actual (atFirstSight h)

    drawing
      :: (a -> Double)
      -> NonEmpty a
      -> [Chart a]
      -> [View context props model Message]
    drawing timeOf xs =
      map (chart timeOf (max 10 (now - earliest)) (thinned xs) pointedAt)
    line :: MisoString -> (a -> Maybe Double) -> Series a
    line name value = Series (Plain name) (fmap (100 *) . value) 0
    comparison name shown true atLeast =
      Chart
        { title = name
        , unit = "%"
        , series =
            [ line "公表" (Just . shown . (.shown))
            , line "本当の値" (Just . true . (.true))
            ]
        , reference = Nothing
        , atLeast
        }

    -- All runs start at the same time and take the same steps.
    courses =
      [(what, [x | Running x <- outcomes]) | (what, outcomes) <- replays h]
    compared =
      NonEmpty.reverse $
        NonEmpty.zipWith
          ( \n x ->
              Compared{at = x.time, own = x, others = map (nth n . snd) courses}
          )
          (0 :| [1 ..])
          (NonEmpty.reverse actual)
    nth :: Int -> [a] -> Maybe a
    nth n xs = case drop n xs of
      x : _ -> Just x
      [] -> Nothing
    alternatives unit name f atLeast =
      Chart
        { title = name
        , unit
        , series =
            line "あなた" (Just . f . (.own))
              : [ line
                    (alternativeName what)
                    (\x -> f <$> (nth n x.others >>= id))
                | (n, (what, _)) <- zip [0 ..] courses
                ]
        , reference = Nothing
        , atLeast
        }
    fashions =
      H.table_
        []
        [ H.thead_
            []
            [ H.tr_
                []
                [ H.th_ [] [text title]
                | title <- ["話題になった時期", "流行したもの", "その正体"]
                ]
            ]
        , H.tbody_
            []
            [ H.tr_
                []
                [ H.th_ [] [text (date t)]
                , H.td_ [] [text (fadName texts (setup (game h)).seed fad)]
                , H.td_ [] [text (fateWords fate')]
                ]
            | (t, fad, fate') <- fates (game h)
            ]
        ]
    fateWords = \case
      Harmless -> "ただの流行"
      Brewing -> "バブルの芽。まだ膨らんでいない"
      Withered -> "バブルの芽。景気が乱れて枯れた"
      Growing began -> date began <> "からバブルが膨張中"
      Bursted began ended -> date began <> "からバブルになり、" <> date ended <> "に崩壊"
      Landed began ended ->
        date began <> "からバブルになり、" <> date ended <> "から静かにしぼんだ"
    results =
      H.table_
        []
        [ H.thead_
            []
            [ H.tr_
                []
                ( H.th_ [] [text "政策"]
                    : [H.th_ [] [text (fieldName f)] | f <- [minBound .. maxBound]]
                      <> [H.th_ [] [text "結末"]]
                )
            ]
        , H.tbody_ [] $
            result "あなた" (fmap publish actual) (ownFate (Game.phase (game h)))
              : [ result (alternativeName what) reports (fate outcomes)
                | (what, outcomes) <- replays h
                , Just reports <- [NonEmpty.nonEmpty (reverse [publish x | Running x <- outcomes])]
                ]
        ]
    result name reports end =
      H.tr_ [] $
        H.th_ [] [text name]
          : [ H.td_ [] [text (gradeName m.grade)]
            | m <- assess (since 0 reports)
            ]
            <> [H.td_ [] [text end]]
    fate outcomes = case [x.time | Collapsed _ x <- outcomes] of
      t : _ -> date t <> "に崩壊"
      [] -> "無事"
    ownFate = \case
      Game.Over (Game.Defeated _) -> date now <> "に崩壊"
      _ -> "無事"

data Seen = Seen{true :: !Snapshot, shown :: !Report}

data Compared = Compared
  {at :: !Double, own :: !Snapshot, others :: ![Maybe Snapshot]}

-- | Enough points for a smooth line, and always the newest.
thinned :: NonEmpty a -> NonEmpty a
thinned xs@(newest :| _) =
  newest
    :| [x | (n, x) <- zip [0 ..] (NonEmpty.toList xs), n > 0, n `mod` step == 0]
  where
    step = max 1 (length xs `div` 240) :: Int

section
  :: MisoString
  -> MisoString
  -> ([Chart a] -> [View context props model Message])
  -> [Chart a]
  -> View context props model Message
section title explanation draw drawings =
  H.section_
    []
    [ H.h2_ [] [text title]
    , H.p_ [] [text explanation]
    , H.div_
        [HP.class_ "charts", HE.onPointerLeave (const (PointAt Nothing))]
        (draw drawings)
    ]

alternativeName :: Alternative -> MisoString
alternativeName = \case
  Unchanged -> "据え置き"
  ByTheBook -> "教科書どおり"

-- * The nature of the country

data Trait = Trait
  { name :: !MisoString
  , here, usual :: !MisoString
  , differs :: !Bool
  , meaning :: !MisoString
  }

nature :: Scenario -> View context props model Message
nature world =
  H.section_
    []
    $ [ H.h2_ [] [text "この国の本当の性質"]
      , if null special
          then H.p_ [] [text "「ふつうの国」と変わるところはありません。"]
          else H.p_ [] [text "「ふつうの国」と違うところです。"]
      ]
      <> [listing special | not (null special)]
      <> [ H.details_
             [HP.class_ "table"]
             [H.summary_ [] [text "ふつうの国とほぼ同じ性質も見る"], listing common]
         | not (null common)
         ]
  where
    (special, common) =
      partition
        (.differs)
        (traits world <> politics world <> scarcity world)
    listing rows =
      H.div_
        [HP.class_ "table"]
        [ H.table_
            [HP.class_ "traits"]
            [ H.thead_ [] [H.tr_ [] [H.th_ [] [text x] | x <- ["性質", "この国", "ふつうの国", "どう効くか"]]]
            , H.tbody_
                []
                [ H.tr_ [] [H.th_ [] [text t.name], H.td_ [] [text t.here], H.td_ [] [text t.usual], H.td_ [] [text t.meaning]]
                | t <- rows
                ]
            ]
        ]

traits :: Scenario -> [Trait]
traits world =
  [ number 2 "投資の金利への反応" (.investmentRateSensitivity) "大きいほど、利上げで企業の投資が減る。小さい国では金利が効きにくい。"
  , number 2 "消費の金利への反応" (.consumptionRateSensitivity) "大きいほど、利上げで家計が買い物を控える。"
  , share "労働者が持つ国債" (.workerBondShare) "家計が持つ国債のうちの割合。高いほど、利上げで増えた利子が買い物に回り、引き締めが弱まる。"
  , share "労働者が持つ預金" (.workerDepositShare) "高いほど、預金の利子が広く行き渡る。"
  , number 3 "資産から使う割合(労働者)" (.workerWealthSpending) "資産が増えたとき、1年にどれだけ買い物に回すか。"
  , number 3 "資産から使う割合(資産層)" (.ownerWealthSpending) "資産が増えたとき、1年にどれだけ買い物に回すか。"
  , number 2 "投資の利益への反応" (.investmentProfitSensitivity) "大きいほど、もうかると投資が増え、景気の波が大きくなる。"
  , number 2 "投資の稼働率への反応" (.investmentUtilisationSensitivity) "大きいほど、設備が忙しくなると投資が増える。"
  , number 3 "投資の強気への反応" (.investmentConfidenceSensitivity) "大きいほど、楽観と悲観が投資を振り回す。"
  , number 2 "利益が生む強気" (.confidenceProfitWeight) "大きいほど、好況が強気を呼び、強気が好況を呼ぶ。"
  , number 2 "忙しさが生む強気" (.confidenceUtilisationWeight) "大きいほど、好況が強気を呼び、強気が好況を呼ぶ。"
  , number 2 "返済の重さが冷ます強気" (.confidenceDebtWeight) "大きいほど、借金が重くなると早く弱気に転じる。"
  , number 1 "気分が変わるまでの年数" (.confidenceLag) "短いほど、強気と弱気が急に入れ替わる。"
  , number 3 "投機のための借入" (.speculation) "大きいほど、強気のときに借金が膨らむ。"
  , number 1 "倒産の連鎖しやすさ" (.defaultSensitivity) "大きいほど、返済が重くなったとき倒産が一気に増え、銀行が傷む。"
  , number 2 "社会の脆さ" (.socialFragility) "大きいほど、同じ危機でも社会の安定度が速く下がる。"
  , share "就任前の政府の債務" (.initialPublicDebt) "GDP比。多いほど、利上げで民間が受け取る利子も増える。"
  , share "就任前の企業の債務" (.initialFirmDebt) "GDP比。多いほど、利上げと不況に弱い。"
  ]
    <> [ number
           2
           name
           (degree . (.doctrine))
           ("0ならMMT寄り、1なら標準的な経済学寄り。" <> meaning)
       | (name, meaning, degree, _, always) <- doctrineItems
       , always || world.authority /= ConsolidatedGovernment
       ]
    <> [ x
       | p.openness > 0
       , x <-
           [ share "貿易の大きさ" (.openness) "平常時の輸出と輸入の、GDP比。大きいほど、為替レートと外国の景気に振り回される。"
           , share "平常の外貨準備" (.initialForeignReserves) "GDP比。この半分を割ると、投資家が不安になって通貨を売る。"
           , number 1 "通貨の売られやすさ" (.currencyFragility) "大きいほど、物価への信頼や外貨準備を失ったときに、通貨が大きく売られる。"
           ]
       ]
  where
    p = world.params
    typical = if p.openness > 0 then opened baseline else baseline
    number digits = trait (fixed digits)
    share = trait (percent 0)
    trait display name f meaning =
      Trait
        { name
        , here = display (f p)
        , usual = display (f typical)
        , differs = abs (f p - f typical) > 0.15 * f typical
        , meaning
        }

politics :: Scenario -> [Trait]
politics world = case world.authority of
  ConsolidatedGovernment -> []
  IndependentGovernment mind -> temper mind
  PersuadableGovernment mind -> temper mind
  BargainingGovernment mind -> temper mind
  where
    temper mind =
      [ row "就任時の政府の倹約ぶり" (fixed 2 mind.austerity) (fixed 2 moderate.austerity) (mind.austerity /= moderate.austerity) $
          "0なら景気に合わせて支出する。大きいほど、赤字を減らすために支出を削る。"
            <> (if mind.austerity > 0 then "この国では" <> date mind.austerityBegins <> "から、赤字をGDPの" <> percent 1 mind.targetDeficit <> "にしようとする。" else "")
      , row "就任時の政府の気前のよさ" (fixed 1 mind.generosity) (fixed 1 moderate.generosity) (mind.generosity /= moderate.generosity) "大きいほど、不況のときに給付や減税をしやすい。"
      ]
    row name here usual differs meaning = Trait{..}

scarcity :: Scenario -> [Trait]
scarcity world =
  [ Trait
      { name = "資源の不足"
      , here = date s.begins <> "から" <> duration (s.ends - s.begins)
      , usual = "なし"
      , differs = True
      , meaning =
          "生産能力が"
            <> percent 0 s.capacityLoss
            <> "減り、費用が上がる。終わりが近いなら待てるが、長引くと予想インフレ率に根づく。"
      }
  | s <- world.shocks
  ]

-- * Equations

-- | The equations that matter most, with the coefficients of this country.
formulas :: Params -> View context props model Message
formulas p =
  H.section_
    []
    [ H.h2_ [] [text "この世界を動かす式"]
    , H.p_ [] [text "主なものだけを、この国の係数を入れて示します。全部の式は、設計書の5章にあります。"]
    , H.dl_
        [HP.class_ "formulas"]
        ( concat
            [ [H.dt_ [] [text name], H.dd_ [] [H.p_ [HP.class_ "formula"] [text formula], H.p_ [] [text explanation]]]
            | (name, formula, explanation) <- equations
            ]
        )
    ]
  where
    equations =
      [ ( "インフレ率"
        , "インフレ率 = 予想 + log(賃金と資源の費用 ÷ 平常の費用) + 0.5 × 品不足"
            <> ( if p.openness > 0
                   then " + " <> fixed 2 p.openness <> " × log(実質為替レート)"
                   else ""
               )
        , "金利は、この式に直接は現れません。景気と賃金、そして予想を通じて、遅れて効きます。"
        )
      , ( "企業の投資"
        , "投資率の変化 = "
            <> fixed 2 p.investmentProfitSensitivity
            <> " × 利益 + "
            <> fixed 2 p.investmentUtilisationSensitivity
            <> " × 稼働率 + "
            <> fixed 3 p.investmentConfidenceSensitivity
            <> " × 強気 − "
            <> fixed 2 p.investmentRateSensitivity
            <> " × 実質金利"
        , "それぞれ、平常からのずれを使います。銀行が貸し渋ると、投資はその分だけ減ります。"
        )
      , ( "社会の安定度"
        , "1年に失われる安定度 = "
            <> fixed 2 p.socialFragility
            <> " × 危機の深さ ×(1.5 − 信頼)"
        , "危機の深さは、貸し渋り、10%を超える物価の変動、15%を超える失業から決まります。信頼が厚いほどゆっくり下がり、危機が去ると約4年かけて戻ります。0%になると体制が崩壊します。"
        )
      , ( "政府の赤字と民間の貯蓄"
        , "政府の赤字 = 家計の貯蓄 + 企業の貯蓄 + 銀行の貯蓄"
            <> (if p.openness > 0 then " + 外国の貯蓄" else "")
        , "会計上、いつでも成り立ちます。政府が赤字を減らすと、ほかの誰かの貯蓄が同じだけ減ります。"
        )
      ]
        <> [ ( "為替レート"
             , "市場が望む通貨安 = 2 × (外国の実質金利 − この国の実質金利) + 0.3 × 対外純債務 + 2 × 外貨買い + 資金の流出 + "
                 <> fixed 1 p.currencyFragility
                 <> " × 不信"
             , "為替レートは、この水準との差を半年ほどで埋めます。不信は、物価への信頼が半分を割ったときと、外貨準備が平常の半分を割ったときに生まれます。利上げと外貨売りは通貨を高くしますが、外貨は使えば減ります。"
             )
           | p.openness > 0
           ]
