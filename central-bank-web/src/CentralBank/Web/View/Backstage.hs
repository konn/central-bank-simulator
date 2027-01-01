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
import CentralBank.Economy
import CentralBank.Economy.Dynamics
  ( Flows (..)
  , Habit (..)
  , Habits (..)
  , Inputs (..)
  , Markets (..)
  , Opinion (..)
  , Outlook (..)
  , Quote (..)
  , degreeOf
  , plasticity
  , shaped
  )
import CentralBank.Economy.Params (Doctrine (..), Params (..))
import CentralBank.Economy.State (State (..))
import CentralBank.Game (setup)
import CentralBank.Game qualified as Game
import CentralBank.Hindsight
import CentralBank.Report (Report (..), publish)
import CentralBank.Simulation (Scenario (..))
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Briefing (since)
import CentralBank.Web.Model (Choice, Message (..))
import CentralBank.Web.Texts (Texts)
import CentralBank.Web.Traits (Trait (..), traitsOf)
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
      , H.p_
          [HP.class_ "hint"]
          [ text
              ( "この回は、前の版で始めたものです。本当の値は"
                  <> date earliest
                  <> "から後の分しか残っていません。「別の政策をとっていたら」は、今の版の仕組みで最初からやり直した結果なので、参考までに見てください。"
              )
          | continued
          ]
      , nature habits world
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
             "経験が変えた気質"
             "就任したときの性質を100%として、その後の経験でどれだけ変わったかを示します。変わる幅は±25%までです。「過熱しやすさ」は、平穏と低金利が続くとゆっくり上がり、銀行危機、大量の失業、バブルの崩壊で下がります。ほかの3つは、危機で1〜2年のうちに上がり、落ち着いた時期が続くと8年ほどかけて下がります。どちらでもない間は、そのまま残ります。前任者が残した危機では、それより悪化したときだけ変わります。"
             (drawing (.time) actual)
             [ Chart
                 { title = "気質の変化(就任時 = 100%)"
                 , unit = "%"
                 , series =
                     [ line name (Just . (\x -> 1 + plasticity * degreeOf habit x.inputs.habits))
                     | (name, habit, relevant) <-
                         [ ("過熱しやすさ", Boldness, True)
                         , ("先を読む人", Alertness, world.params.doctrine.foresight > 0)
                         , ("通貨の売られやすさ", Flightiness, world.params.openness > 0)
                         , ("社会の脆さ", Brittleness, True)
                         ]
                     , relevant
                     ]
                 , reference = Nothing
                 , atLeast = (80, 120)
                 }
             ]
         | world.learning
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
             "賃上げの波"
             "労働組合の賃上げ要求がほかの業界に広がると、賃金の伸びが最大で年3ポイント上がり、その費用が物価に移ります。物価高と人手不足で勢いづき、物価への信頼と失業で弱まります。1年を過ぎると、人々は疲れて勢いが落ちていきます。兆しの多くは、広がらずに消えます。"
             (drawing (.time) actual)
             [ Chart
                 { title = "賃上げの波の勢い"
                 , unit = "%"
                 , series = [line "勢い" (Just . waveMomentum)]
                 , reference = Nothing
                 , atLeast = (0, 100)
                 }
             ]
         | any ((> 0) . waveMomentum) actual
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
         , formulas (shaped habits world.params)
         ]
  where
    world = (setup (game h)).scenario
    habits = (NonEmpty.head actual).inputs.habits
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

    -- A game from an earlier version has lost its first instants.
    missing =
      round
        ((earliest + fromIntegral world.priorYears) * fromIntegral stepsPerYear)
    continued = missing > 0
    -- All runs start at the same time and take the same steps.
    courses =
      [(what, [x | Running x <- outcomes]) | (what, outcomes) <- replays h]
    compared =
      NonEmpty.reverse $
        NonEmpty.zipWith
          ( \n x ->
              Compared
                { at = x.time
                , own = x
                , others = map (nth (missing + n) . snd) courses
                }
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
            result
              "あなた"
              (if continued then Game.history (game h) else fmap publish actual)
              (ownFate (Game.phase (game h)))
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

nature :: Habits -> Scenario -> View context props model Message
nature habits world =
  H.section_
    []
    $ [ H.h2_ [] [text "この国の本当の性質"]
      , H.p_ [] [text ("人々が標準的な経済学の通りに動く世界と比べて、" <> (if null special then "変わるところはありません。" else "違うところです。"))]
      , H.p_ [HP.class_ "hint"] [text "比べる相手を、ここでは「標準の世界」と呼びます。国債が増えると、家計は将来の増税に備え、投資家は高い金利を求め、政府は税率を上げます。企業は冷静で、誰もが先を読んで動きます。現実の平均的な国を表すものではありません。どの国も、標準の世界と、人々がMMT(現代貨幣理論)の通りに動く世界との間のどこかにあります。"]
      ]
      <> [listing special | not (null special)]
      <> [ H.details_
             []
             [H.summary_ [] [text "標準の世界とほぼ同じ性質も見る"], listing common]
         | not (null common)
         ]
  where
    (special, common) = partition (isJust . (.contrast)) (traitsOf habits world)
    listing rows = H.ul_ [HP.class_ "traits"] (map item rows)
    item t =
      H.li_ [] $
        [ H.h3_ [] [text t.name]
        , H.span_
            [HP.class_ "values"]
            [H.b_ [] [text (t.here <> foldMap (" → いま " <>) t.nowadays)], text (" / 標準の世界 " <> t.usual)]
        ]
          <> [H.p_ [] [text story] | Just story <- [t.contrast]]
          <> [H.small_ [] [text t.meaning]]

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
