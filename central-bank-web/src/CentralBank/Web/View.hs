-- | The screens of the game.
module CentralBank.Web.View (view) where

import Data.Foldable (toList)
import Data.Maybe (isJust)
import Miso (Attribute, text)
import Miso qualified
import Miso.Html.Element qualified as H
import Miso.Html.Event qualified as HE
import Miso.Html.Property qualified as HP
import Miso.String (MisoString, fromMisoString, ms)
import Text.Read (readMaybe)

import CentralBank.Countries
import CentralBank.Economy (Collapse, Regime (..), stepsPerYear)
import CentralBank.Game
import CentralBank.Report
import CentralBank.Web.Dial
import CentralBank.Web.Model
import CentralBank.Web.View.Chart
import CentralBank.Web.View.Words

type View context props = Miso.View context props Model Message

view :: Model -> View context props
view model = case model.screen of
  Choosing problem -> choosing model.choice (isJust problem)
  Playing s -> playing model.choice s

-- * Before the game

choosing :: Choice -> Bool -> View context props
choosing c failed =
  H.main_
    [HP.class_ "choosing"]
    [ H.header_
        []
        [ H.h1_ [] [text "中央銀行総裁"]
        , H.p_ [] [text "金利と国債を動かして、ひとつの国の経済を預かる。任期のない箱庭で、何度でも試せます。"]
        ]
    , H.fieldset_
        []
        ( H.legend_ [] [text "あなたの権限"]
            : [ card "mandate" (mandateName m) (mandateStory m) (m == c.mandate) (ChooseMandate m)
              | m <- [minBound .. maxBound]
              ]
        )
    , H.fieldset_
        [HP.class_ "countries"]
        ( H.legend_ [] [text "治める国"]
            : [ card "country" (countryName x) (countryStory x) (x == c.country) (ChooseCountry x)
              | x <- countriesFor c.mandate
              ]
        )
    , H.fieldset_
        [HP.class_ "options"]
        [ H.legend_ [] [text "条件"]
        , toggle c.fluctuating "景気の揺らぎを入れる" (ChooseFluctuating (not c.fluctuating))
        , toggle
            (c.regime == Overthrowable)
            "社会不安が限界に達したら、体制が崩壊して終わる"
            (ChooseRegime (if c.regime == Overthrowable then Unshakeable else Overthrowable))
        , H.label_
            [HP.class_ "seed"]
            [ text "乱数の種"
            , H.input_
                [ HP.type_ "number"
                , HP.min_ "0"
                , HP.max_ "999999999"
                , HP.value_ (ms (fromIntegral c.seedNumber :: Int))
                , HE.onInput \typed ->
                    maybe (ChooseSeed c.seedNumber) (ChooseSeed . fromInteger . max 0 . min 999999999) (readMaybe (fromMisoString typed))
                ]
            , H.small_ [] [text "同じ種と同じ決定なら、同じ経過になります"]
            ]
        ]
    , H.div_
        [HP.class_ "go"]
        ( H.button_ [HP.class_ "primary", HE.onClick Start] [text "就任する"]
            : [H.p_ [HP.role_ "alert"] [text "この国の経済は成り立ちません。別の国を選んでください。"] | failed]
        )
    ]

card
  :: MisoString
  -> MisoString
  -> MisoString
  -> Bool
  -> Message
  -> View context props
card group name story chosen message =
  H.label_
    [HP.classList_ [("card", True), ("chosen", chosen)]]
    [ H.input_ [HP.type_ "radio", HP.name_ group, HP.checked_ chosen, HE.onChange (const message)]
    , H.b_ [] [text name]
    , H.span_ [] [text story]
    ]

toggle :: Bool -> MisoString -> Message -> View context props
toggle on label message =
  H.label_
    [HP.class_ "toggle"]
    [ H.input_ [HP.type_ "checkbox", HP.checked_ on, HE.onChange (const message)]
    , text label
    ]

-- * During the game

playing :: Choice -> Session -> View context props
playing c s =
  H.main_
    [HP.class_ "playing"]
    [ H.header_
        []
        [ H.h1_ [] [text (countryName c.country)]
        , H.p_ [HP.class_ "date"] [text (date now.time)]
        , H.p_ [HP.class_ "mandate"] [text (mandateName c.mandate)]
        , H.div_
            [HP.class_ "speeds", HP.role_ "group", HP.aria_ "label" "時間の速さ"]
            [ H.button_
                [HP.aria_ "pressed" (if v == s.speed then "true" else "false"), HE.onClick (SetSpeed v)]
                [text (speedName v)]
            | v <- [minBound .. maxBound]
            ]
        , toggle s.skipsMeetings "定例会合を省く" (SkipMeetings (not s.skipsMeetings))
        , H.button_ [HE.onClick Leave] [text "国を選び直す"]
        ]
    , H.div_
        [HP.class_ "desk"]
        [ H.section_ [HP.class_ "panel"] (panel c s)
        , H.section_
            [HP.class_ "board"]
            [ conditions now
            , H.div_
                [HP.class_ "charts", HE.onPointerLeave (const (PointAt Nothing))]
                (map (chart reports s.pointedAt) charts)
            , H.div_ [HP.class_ "papers"] [press s, table (toList reports)]
            ]
        ]
    ]
  where
    now = latestReport s.game
    reports = history s.game

panel :: Choice -> Session -> [View context props]
panel c s = case phase s.game of
  InMeeting occasion ->
    [ H.h2_ [] [text (occasionTitle now.time occasion)]
    , H.p_ [] [text (occasionStory occasion)]
    ]
      <> dials True
      <> [ H.button_
             [HP.class_ "primary", HE.onClick Conclude]
             [text (if s.draft == standing s.game then "現状維持で進める" else "この内容で決定する")]
         ]
      <> government
  Underway ->
    [ H.h2_ [] [text "政策を実施中"]
    , H.p_ [] [text ("次の定例会合まで、あと" <> weeks <> "週")]
    ]
      <> dials False
      <> [H.button_ [HE.onClick CallMeeting] [text "臨時会合を開く"]]
      <> government
  Over why -> downfall why now.time
  where
    now = latestReport s.game
    weeks =
      ms
        ( round
            ( 52
                * fromIntegral (ticksUntilMeeting s.game)
                / fromIntegral stepsPerYear
                :: Double
            )
            :: Int
        )
    dials open =
      [ knob open (standing s.game) s.draft (awaitingApproval s.game) d
      | d <- dialsFor c.mandate
      ]
    government = case c.mandate of
      WholeGovernment -> []
      CentralBankOnly ->
        [ H.h3_ [] [text "政府が決めていること"]
        , facts
            [ ("政府支出", "平時のGDPの" <> percent 1 now.spendingShare)
            , ("税率", percent 1 now.taxRate)
            , ("現金給付", if payments > 0 then "GDP比で年" <> percent 1 payments else "なし")
            ]
        ]
    payments = now.workerRelief + now.ownerRelief

    knob open old new pending dial =
      H.div_
        [HP.classList_ [("dial", True), ("changed", before /= after)]]
        ( [ H.label_
              []
              [ H.span_ [] [text (dialName dial)]
              , H.output_
                  []
                  [ text $
                      if before == after
                        then dialValue dial after
                        else dialValue dial before <> " → " <> dialValue dial after
                  ]
              , H.input_ $
                  [ HP.type_ "range"
                  , HP.min_ (fixed 2 range.lowest)
                  , HP.max_ (fixed 2 range.highest)
                  , HP.step_ (fixed 2 range.notch)
                  , HP.value_ (fixed 2 after)
                  , HE.onInput \typed -> maybe (Turn dial after) (Turn dial) (readMaybe (fromMisoString typed))
                  ]
                    <> [HP.disabled_ | not open]
              ]
          , H.small_ [] [text (dialHelp dial)]
          ]
            <> [ H.small_
                   [HP.class_ "pending"]
                   [ text
                       ( "承認待ち("
                           <> date
                             (fromIntegral p.due / fromIntegral stepsPerYear)
                           <> "に発効)"
                       )
                   ]
               | dial == BankSupport
               , Just p <- [pending]
               ]
        )
      where
        range = rangeOf dial
        before = reading dial old
        after = reading dial new

downfall :: Collapse -> Double -> [View context props]
downfall why t =
  [ H.article_
      [HP.class_ "downfall"]
      [ H.p_ [HP.class_ "edition"] [text ("号外 " <> date t)]
      , H.h2_ [] [text (downfallTitle why)]
      , H.p_ [] [text (downfallStory why)]
      ]
  , H.button_ [HP.class_ "primary", HE.onClick Start] [text "同じ条件でやり直す"]
  , H.button_ [HE.onClick Leave] [text "国を選び直す"]
  ]

-- * Statistics

conditions :: Report -> View context props
conditions now =
  H.dl_
    [HP.class_ "conditions"]
    [ item [HP.class_ (mood now.alarm)] "社会情勢" (icon now.alarm <> alarmName now.alarm)
    , item [] "総裁への信頼" (fixed 0 (100 * now.trust) <> " / 100")
    , item [] "長期金利" (percent 1 now.longRate)
    , item [] "貸出金利" (percent 1 now.loanRate)
    , item [] "財政赤字" (percent 1 now.deficit)
    , item [] "国債の利払い" (percent 1 now.publicInterest)
    , item [] "中央銀行の国債保有" (percent 0 now.centralBankBondShare)
    , item [] "銀行の貸出姿勢" lending
    ]
  where
    mood = \case
      Quiet -> "quiet"
      Warning -> "warning"
      Emergency -> "emergency"
    icon = \case Quiet -> "○ "; Warning -> "▲ "; Emergency -> "■ "
    lending
      | now.creditSupply >= 0.99 = "通常"
      | now.creditSupply >= 0.5 = "貸し渋り"
      | now.creditSupply > 0.01 = "深刻な貸し渋り"
      | otherwise = "停止"

item
  :: [Attribute Model Message] -> MisoString -> MisoString -> View context props
item attributes label content =
  H.div_ attributes [H.dt_ [] [text label], H.dd_ [] [text content]]

facts :: [(MisoString, MisoString)] -> View context props
facts rows =
  H.dl_ [HP.class_ "facts"] [item [] label content | (label, content) <- rows]

charts :: [Chart]
charts =
  [ Chart
      { title = "物価と金利"
      , series =
          [ Series "インフレ率" (percentOf (.inflation))
          , Series "政策金利" (percentOf (.policyRate))
          ]
      , reference = Just (2, "物価目標 2%")
      , atLeast = (0, 6)
      }
  , Chart
      { title = "雇用と生産"
      , series =
          [ Series "失業率" (percentOf (.unemployment))
          , Series "GDPギャップ" (percentOf (.outputGap))
          ]
      , reference = Nothing
      , atLeast = (-4, 8)
      }
  , Chart
      { title = "債務(GDP比)"
      , series =
          [ Series "政府" (percentOf (.publicDebt))
          , Series "企業" (percentOf (.firmDebt))
          ]
      , reference = Nothing
      , atLeast = (0, 100)
      }
  , Chart
      { title = "銀行の自己資本比率"
      , series = [Series "自己資本比率" (percentOf (.capitalAdequacy))]
      , reference = Just (7, "これを割ると貸し渋り")
      , atLeast = (0, 12)
      }
  ]
  where
    percentOf f x = 100 * f x

press :: Session -> View context props
press s =
  H.section_
    [HP.class_ "press"]
    [ H.h3_ [] [text "報道"]
    , case take 12 (news s.game) of
        [] -> H.p_ [] [text "大きな出来事はまだありません。"]
        recent ->
          H.ol_
            []
            [H.li_ [] [H.time_ [] [text (date n.time)], text (headline n.event)] | n <- recent]
    ]

-- | The numbers behind the charts, one row per quarter.
table :: [Report] -> View context props
table reports =
  H.details_
    [HP.class_ "table"]
    [ H.summary_ [] [text "数値を表で見る(四半期ごと)"]
    , H.table_
        []
        [ H.thead_ [] [H.tr_ [] (H.th_ [] [text "時期"] : [H.th_ [] [text s.name] | s <- columns])]
        , H.tbody_
            []
            [ H.tr_ [] (H.th_ [] [text (date x.time)] : [H.td_ [] [text (fixed 1 (s.value x))] | s <- columns])
            | x <- take 40 (filter quarterly reports)
            ]
        ]
    ]
  where
    columns = concatMap (.series) charts
    quarterly x =
      round (x.time * fromIntegral stepsPerYear) `mod` (stepsPerYear `div` 4)
        == 0
