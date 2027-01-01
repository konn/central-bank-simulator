-- | The screens of the game.
module CentralBank.Web.View (view) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust)
import Miso (Attribute, text)
import Miso qualified
import Miso.CSS qualified as CSS
import Miso.Html.Element qualified as H
import Miso.Html.Event qualified as HE
import Miso.Html.Property qualified as HP
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified as MS
import Text.Read (readMaybe)

import CentralBank.Assessment
import CentralBank.Assignments
import CentralBank.Council hiding (demandOf)
import CentralBank.Countries hiding (trading)
import CentralBank.Economy (Regime (..), stepsPerYear)
import CentralBank.Economy.Dynamics
  ( PolicyInput (..)
  , financeWeight
  , jobWeight
  , priceWeight
  )
import CentralBank.Economy.Params (leaning)
import CentralBank.Fiscal
  ( Appeal (..)
  , Party
  , Rapport (..)
  , persuasion
  , unattached
  )
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Replay (Change (..), Course (..))
import CentralBank.Report
import CentralBank.Simulation (Action (..), Scenario (..))
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Archive hiding (Details)
import CentralBank.Web.Briefing
import CentralBank.Web.Choice (setupOf)
import CentralBank.Web.Dial
import CentralBank.Web.Influence
import CentralBank.Web.Model
import CentralBank.Web.Press
import CentralBank.Web.Statistic
import CentralBank.Web.Tab
import CentralBank.Web.Texts (Texts (..))
import CentralBank.Web.Theme (Theme, themeFrom, themeKey)
import CentralBank.Web.View.Backstage
import CentralBank.Web.View.Chart
import CentralBank.Web.View.Glossary
import CentralBank.Web.View.Words

type View context props = Miso.View context props Model Message

view :: Texts -> Model -> View context props
view texts model
  | model.readsGuide = guide texts model.choice
  | otherwise = case model.screen of
      Choosing problem ->
        choosing
          texts
          model.theme
          model.archive
          model.delivery
          model.nextLabel
          model.choice
          (isJust problem)
      Reviewing r -> reviewing texts r
      Playing s
        | Just hindsight <- s.backstage ->
            backstage texts model.choice s.pointedAt hindsight
        | otherwise ->
            playing texts model.theme model.audible model.pace model.choice s

-- * Before the game

choosing
  :: Texts
  -> Theme
  -> [Entry]
  -> Maybe Delivery
  -> MisoString
  -> Choice
  -> Bool
  -> View context props
choosing texts theme archive delivery title c failed =
  H.main_
    [HP.class_ "choosing"]
    $ [ H.a_
          [ HP.class_ "ribbon"
          , HP.href_ "https://github.com/konn/central-bank-simulator"
          , HP.target_ "_blank"
          , HP.rel_ "noopener"
          ]
          [H.span_ [] [text "Fork me on GitHub"]]
      , H.header_
          []
          [ H.h1_ [] [text texts.title]
          , H.p_ [] [text "金利と国債を動かして、ひとつの国の経済を預かる。何度でも試せる箱庭です。"]
          , H.div_
              [HP.class_ "choices"]
              [ H.button_ [HE.onClick (ReadGuide True)] [text "はじめての方へ: 手引きを読む"]
              , themes theme
              ]
          ]
      ]
      <> [records texts archive delivery]
      <> [ H.fieldset_
             []
             ( H.legend_ [] [text "遊び方"]
                 : [ card "venture" (ventureName texts v) (ventureStory texts v) (v == c.venture) (ChooseVenture v)
                   | v <- [minBound .. maxBound]
                   ]
             )
         , H.fieldset_
             [HP.class_ "countries"]
             ( H.legend_ [] [text "中央銀行の独立性"]
                 : H.p_ [HP.class_ "hint"] [text "独立性が下がるほど、財政にも手が届くようになります。"]
                 : [ card "mandate" (mandateName texts m) (mandateStory texts m) (m == c.mandate) (ChooseMandate m)
                   | m <- [minBound .. maxBound]
                   ]
             )
         , H.fieldset_
             [HP.class_ "countries"]
             ( H.legend_ [] [text "治める国"]
                 : case c.venture of
                   FreePlay ->
                     [ card "country" (countryName texts x) (countryStory texts x) (x == c.country) (ChooseCountry x)
                     | x <- countriesFor c.mandate
                     ]
                   Assigned -> onOffer (not . inCrisis)
             )
         ]
      <> [ H.fieldset_
             [HP.class_ "countries"]
             (H.legend_ [] [text "危機のさなかに引き継ぐ国"] : onOffer inCrisis)
         | c.venture == Assigned
         ]
      <> [ H.fieldset_
             [HP.class_ "options"]
             ( H.legend_ [] [text "条件"]
                 : ( case c.venture of
                       Assigned -> [H.p_ [HP.class_ "hint"] [text "揺らぎと出来事があり、統計には遅れと誤差があります。人々が標準的な経済学の通りに動くか、MMT(現代貨幣理論)の通りに動くかも、国ごとに違います。任期は5年で、社会の安定度が0%になると体制が崩壊します。経済の裏側は、終わった後に見られます。"]]
                       FreePlay -> conditionsOnOffer
                   )
                   <> [ H.label_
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
             )
         ]
      <> [economics c | c.venture == FreePlay]
      <> [ H.div_
             [HP.class_ "go"]
             ( naming texts c "next" title
                 : H.small_ [] [text "空欄なら、国の名前になります。後からでも変えられます。"]
                 : H.button_ [HP.class_ "primary", HE.onClick Start] [text "就任する"]
                 : [H.p_ [HP.role_ "alert"] [text "この国の経済は成り立ちません。別の国を選んでください。"] | failed]
             )
         ]
  where
    onOffer wanted =
      [ card
          "assignment"
          (assignmentName texts x)
          (assignmentStory texts x)
          (x == c.assignment)
          (ChooseAssignment x)
      | x <- assignmentsFor c.mandate
      , wanted x
      ]
    conditionsOnOffer =
      [ toggle
          c.fluctuating
          ( case c.mandate of
              WholeGovernment -> "景気の揺らぎと、突然の出来事を入れる"
              _ -> "景気の揺らぎ、突然の出来事、政権交代を入れる"
          )
          (ChooseFluctuating (not c.fluctuating))
      , toggle
          (c.fluctuating && c.eventful)
          "年を追うごとに出来事が激しくなり、バブルや賃上げの波も起きる"
          (ChooseEventful (not c.eventful))
      , toggle
          c.trading
          "外国と貿易する(為替レートが動き、為替介入ができる)"
          (ChooseTrading (not c.trading))
      ]
        <> [ toggle
               c.pressing
               "政府も中央銀行に要求してくる(断ると、再任や要望に響く)"
               (ChoosePressing (not c.pressing))
           | c.mandate == CentralBankWithInfluence
           ]
        <> [ toggle
               c.learning
               "企業や国民の気質が、経験によって少しずつ変わる"
               (ChooseLearning (not c.learning))
           , toggle
               (c.tenured == Terms)
               ("任期を" <> ms yearsPerTerm <> "年とし、信頼が低いと再任されない")
               (ChooseTenure (if c.tenured == Terms then Endless else Terms))
           , toggle
               (c.surveying == Surveyed)
               "統計は遅れて公表され、誤差があり、後から改定される"
               (ChoosePrecision (if c.surveying == Surveyed then Exact else Surveyed))
           , toggle
               (c.regime == Overthrowable)
               "社会の安定度が0%になったら、体制が崩壊して終わる"
               (ChooseRegime (if c.regime == Overthrowable then Unshakeable else Overthrowable))
           ]

-- | The games that the browser keeps.
records :: Texts -> [Entry] -> Maybe Delivery -> View context props
records texts archive delivery =
  H.section_
    [HP.class_ "archive"]
    ( ( if null archive
          then []
          else [H.h2_ [] [text "これまでの記録"], H.ul_ [] (map row recent)]
      )
        <> [ H.details_
               []
               [ H.summary_ [] [text ("さらに前の記録(" <> ms (length older) <> "件)")]
               , H.ul_ [] (map row older)
               ]
           | not (null older)
           ]
        <> [ H.div_
               [HP.class_ "choices"]
               ( [H.button_ [HE.onClick Export] [text "すべてファイルに書き出す"] | not (null archive)]
                   -- static/archive.mjs waits for the file.
                   <> [ H.label_
                          [HP.class_ "file"]
                          [ text "ファイルから読み込む"
                          , H.input_ [HP.type_ "file", HP.accept_ ".json,application/json"]
                          ]
                      , H.input_
                          [ HP.class_ "paste"
                          , HP.type_ "text"
                          , HP.placeholder_ "コピーした記録を貼り付け"
                          , HP.aria_ "label" "コピーした記録"
                          , HP.autocomplete_ "off"
                          ]
                      ]
               )
           ]
        <> [ H.p_ [HP.role_ "status"] [text (deliveryStory x)]
           | Just x <- [delivery]
           ]
        <> [ H.p_
               [HP.class_ "hint"]
               [ text
                   if null archive
                     then "ほかのブラウザでコピーしたり書き出したりした記録を、ここで読み込んで続けられます。"
                     else "記録はこのブラウザの中だけに残ります。ほかのブラウザで続けるには、記録を1件ずつ開いてコピーするか、ファイルに書き出してください。40件を超えると、名前のないものから古い順に消えます。"
               ]
           ]
    )
  where
    (recent, older) = splitAt 3 archive
    row x =
      H.li_
        [Miso.key_ x.key]
        [ H.button_
            [HE.onClick (Open x.key)]
            [ H.b_ [] [text (entryName texts x)]
            , H.span_ [HP.class_ "outcome"] [text (outcome texts x.summary <> "(" <> standingOf x.summary <> ")")]
            , H.small_ [] [text (circumstances texts x)]
            ]
        ]

deliveryStory :: Delivery -> MisoString
deliveryStory = \case
  Unfamiliar -> "このゲームの記録ではないか、途中で切れているようです。"
  Familiar (Receipt 0 0 0 0 0) -> "記録は入っていませんでした。"
  Familiar Receipt{..} ->
    mconcat
      [ ms n <> "件" <> story
      | (n, story) <-
          [ (added, "を読み込みました。")
          , (replaced, "を、より新しい内容に更新しました。")
          , (untouched, "は、ここにある記録と同じか古いので、そのままです。")
          , (refused, "は、空きがないので読み込めませんでした。いらない記録を消してから、もう一度お試しください。")
          , (unreadable, "は、この版では読めませんでした。両方のブラウザでページを再読み込みすると、読めることがあります。")
          ]
      , n > 0
      ]

entryName :: Texts -> Entry -> MisoString
entryName texts x
  | MS.null (MS.strip x.summary.title) = nationName texts x.summary.conditions
  | otherwise = x.summary.title

-- | What the name does not tell.
circumstances :: Texts -> Entry -> MisoString
circumstances texts x =
  MS.intercalate
    "・"
    ( [nation | nation /= entryName texts x]
        <> [mandateName texts x.summary.conditions.mandate, x.updated]
    )
  where
    nation = nationName texts x.summary.conditions

outcome :: Texts -> Summary -> MisoString
outcome texts x =
  maybe "在任中" (endingTitle texts x.conditions.mandate) x.ending

-- | How long the player was in office, and how trusted at the end.
standingOf :: Summary -> MisoString
standingOf x =
  duration x.years <> "・信頼" <> fixed 0 (100 * x.confidence) <> "点"

{- | Lets the player find the game again. The nation is suggested as the name.

Miso writes the 'HP.value_' of a field back whenever it draws, even if it is the same, which
breaks off the input of Japanese. So this gives only the first value, and the field keeps
its own afterwards. Another game needs another field, hence the key.
-}
naming :: Texts -> Choice -> MisoString -> MisoString -> View context props
naming texts c game name =
  H.label_
    [HP.class_ "naming", Miso.key_ ("name of " <> game)]
    [ text "この回の名前"
    , H.input_
        [ HP.type_ "text"
        , HP.maxlength_ "40"
        , HP.placeholder_ (nationName texts c)
        , HP.defaultValue_ name
        , HE.onInput Rename
        , HE.onFocus (Write True)
        , HE.onBlur (Write False)
        ]
    ]

{- | An earlier game. It shows only what was kept, so it works even if this version of the
model cannot reproduce the game.
-}
reviewing :: Texts -> Review -> View context props
reviewing texts r =
  H.main_
    [HP.class_ "reviewing"]
    [ H.header_
        []
        [ H.h1_ [] [text (entryName texts r.entry)]
        , H.p_ [] [text (circumstances texts r.entry)]
        , H.div_
            [HP.class_ "choices"]
            ( [ H.button_
                  [HP.class_ "primary", HE.onClick Resume]
                  [text (if isJust s.ending then "最後の画面を開く" else "続きから再開する")]
              | not r.lost
              ]
                <> [ H.button_ [HE.onClick Start] [text "同じ条件で最初から遊ぶ"]
                   ]
                <> [ -- Browsers let only static/archive.mjs copy, at the very click.
                   H.button_ [HP.data_ "copy" (encodeBrief r.entry r.details)] [text "この記録をコピー"]
                   | not r.lost
                   ]
                <> [ H.button_ [HE.onClick Leave] [text "国を選ぶ画面に戻る"]
                   ]
            )
        , H.p_
            [HP.role_ "status"]
            [ text "ゲームの版が違うため、この回は開き直せません。記録は見られます。"
            | r.lost
            ]
        , H.p_
            [HP.role_ "status"]
            [ text
                if fine
                  then "コピーしました。ほかのブラウザの最初の画面にある「コピーした記録」の欄に貼り付けると、続けられます。"
                  else "コピーできませんでした。最初の画面で、ファイルに書き出してください。"
            | Just fine <- [r.copied]
            ]
        ]
    , H.section_
        [HP.class_ "panel"]
        [ H.h2_ [] [text (outcome texts s)]
        , H.p_ [] [text (standingOf s)]
        , H.p_ [] [text (maybe "まだ任期の途中です。" (endingStory texts c.mandate) s.ending)]
        , achievements (recordOf r.details)
        , reportCard r.details.marks
        , naming texts c r.entry.key s.title
        ]
    , H.section_
        [HP.class_ "policies"]
        [ H.h2_ [] [text "決めたこと"]
        , if null decided
            then H.p_ [] [text "何も変えませんでした。"]
            else
              H.ol_
                [HP.tabindex_ "0"]
                [ H.li_ [] [H.time_ [] [text (date t)], text (MS.intercalate "、" (map changeWords change))]
                | (t, change) <- decided
                ]
        ]
    , evidence
        Evidence
          { trading = trades c
          , precision = (setupOf c).precision
          , lending
          , tab = r.leaf
          , pointedAt = r.inspected
          , before = NonEmpty.last inOffice
          , reports = r.details.reports
          }
    , H.footer_
        []
        ( if r.doomed
            then
              [ H.p_ [HP.role_ "alert"] [text "この記録を消します。元には戻せません。"]
              , H.button_ [HE.onClick Erase] [text "消す"]
              , H.button_ [HE.onClick (Doom False)] [text "やめる"]
              ]
            else [H.button_ [HE.onClick (Doom True)] [text "この記録を消す"]]
        )
    ]
  where
    s = r.entry.summary
    c = s.conditions
    inOffice = since 0 r.details.reports
    decided =
      [ (fromIntegral t / fromIntegral stepsPerYear, change)
      | (t, everything) <- r.details.course.decisions
        -- A promise is over by the next decision, which is not worth a word.
      , let change =
              filter
                (\x -> not (x.setting == "pledging" && x.level == Just 0))
                everything
      , not (null change)
      ]
    lending =
      foldl'
        ( \old x ->
            if x.setting == "emergencyLending"
              then fromMaybe old x.level
              else old
        )
        0
        (concatMap snd r.details.course.decisions)

-- | How far the world of the sandbox follows standard economics.
economics :: Choice -> View context props
economics c =
  H.fieldset_
    [HP.class_ "options economics"]
    [ H.legend_ [] [text "この世界の経済学"]
    , H.p_ [HP.class_ "hint"] [text "右端は、人々が標準的な経済学の通りに動く世界です。先を読んで将来の増税に備え、投資家は国債の増えすぎを嫌います。左へ動かすほど、人々も政府も国債の量を気にしなくなり、左端ではMMT(現代貨幣理論)の通りに動きます。利上げで増えた利子や政府の給付が、そのまま買い物に回ります。はじめは、標準的な経済学にやや近い位置にあります。お金の出入りの帳尻は、どの世界でも必ず合います。"]
    , slider "経済学の傾き" (sum degrees / fromIntegral (length degrees)) (ChooseDoctrine . leaning)
    , H.div_ [HP.class_ "ends"] [H.small_ [] [text "MMTの通り"], H.small_ [] [text "標準的な経済学の通り"]]
    , H.details_
        []
        [ H.summary_ [] [text "項目ごとに変える"]
        , H.div_
            [HP.class_ "items"]
            [ H.div_
                [HP.class_ "dial"]
                [ H.div_ [HP.class_ "setting"] [H.b_ [] [text name], H.output_ [] [text (fixed 2 (degree c.doctrine))]]
                , slider name (degree c.doctrine) (\x -> ChooseDoctrine (set x c.doctrine))
                , H.small_ [] [text meaning]
                ]
            | (name, meaning, degree, set, _) <- items
            ]
        ]
    ]
  where
    -- A player who is the government sets the taxes.
    items =
      [ x
      | x@(_, _, _, _, always) <- doctrineItems
      , always || c.mandate /= WholeGovernment
      ]
    degrees = [degree c.doctrine | (_, _, degree, _, _) <- items]
    slider name value message =
      H.input_
        [ HP.type_ "range"
        , HP.aria_ "label" name
        , HP.min_ "0"
        , HP.max_ "1"
        , HP.step_ "0.05"
        , HP.value_ (fixed 2 value)
        , HE.onInput \typed -> message (max 0 (min 1 (fromMaybe value (readMaybe (fromMisoString typed)))))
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

themes :: Theme -> View context props
themes current =
  H.select_
    [ HP.class_ "theme"
    , HP.aria_ "label" "画面の色"
    , HE.onChange (SetTheme . themeFrom)
    ]
    [ H.option_
        [HP.value_ (themeKey t), HP.selected_ (t == current)]
        [text ("色: " <> themeName t)]
    | t <- [minBound .. maxBound]
    ]

-- * The guide

guide :: Texts -> Choice -> View context props
guide texts c =
  H.main_
    [HP.class_ "guide"]
    $ [ H.header_
          []
          [ H.h1_ [] [text "総裁の手引き"]
          , H.button_ [HP.class_ "primary", HE.onClick (ReadGuide False)] [text "手引きを閉じる"]
          ]
      , H.section_
          []
          [ H.h2_ [] [text "あなたの仕事"]
          , H.p_ [] [text "国の経済を安定させることです。見るべきものは、大きく4つあります。"]
          , H.ul_
              [HP.class_ "goals"]
              [ H.li_ [] [term (Figure s), H.span_ [] [text (guideline s)]]
              | s <- [Inflation, Unemployment, CapitalAdequacy, FirmDebt]
              ]
          , H.p_ [] [text "点線の付いた言葉は、マウスを重ねるか、タップすると説明が出ます。"]
          ]
      , H.section_
          []
          [ H.h2_ [] [text "会合の進め方"]
          , H.ol_
              []
              [ H.li_ [] [text "「事務局の報告」で、目安から外れている指標を探します。"]
              , H.li_ [] [text "統計は少し前のもので、誤差もあります。1回の数字の小さな動きに、振り回されないようにします。"]
              , H.li_ [] [text "つまみを動かします。迷ったら、現状維持でも構いません。"]
              , H.li_ [] [text "決定すると時間が進みます。次の会合や大きな出来事で、自動的に止まります。"]
              , H.li_ [] [text "効果が出そろうまで数年かかります。すぐに変わらなくても、慌てて動かしすぎないのがこつです。"]
              , H.li_ [] [text "社会の安定度が70%を割ると画面が黄色(警告)、40%を割ると赤(非常事態)に変わり、音でも知らせます。早めに手を打ってください。"]
              ]
          ]
      , H.section_
          []
          [ H.h2_ [] [text "任期と再任"]
          , H.p_ [] [text ("任期は" <> ms yearsPerTerm <> "年です。終わりが来ると、総裁への信頼が高いほど高い確率で再任を打診され、続投するか退任するかを選べます。信頼が80点以上なら必ず打診されます(「連絡会議」で独立性の評判が下がっているときを除く)。非常事態の間は打診されません。")]
          , H.p_ [] [text "中央銀行の独立性を守るため、任期の途中で解任されることはありません。自分から辞任することは、いつでもできます。"]
          , H.p_ [] [text "任期のないゲームも、始める前に選べます。"]
          ]
      ]
      <> council
      <> politics
      <> [ H.section_
             []
             ( [ H.h2_ [] [text "操作すると何が起きるか"]
               , H.p_ [] [text "大きな歪みがなく、貿易をする国で、ほかに何も起きないまま、つまみを上げておいたときの目安です。単位はポイントです。下げると、おおむね逆になります。貿易をしない国では、使ったお金が国外へ漏れないので、財政の効き目がこれより3〜7割ほど大きくなります。"]
               , H.p_ [] [text "人々が標準的な経済学の通りに動く世界と、MMT(現代貨幣理論)の通りに動く世界を並べました。実際の国は、その間のどこかにあります。標準的な経済学に近い国ほど、給付や減税の効き目は小さく、利上げが失業を増やし物価を下げる力は強くなります。"]
               ]
                 <> map lever (dialsFor (trades c) mandate <> requestsFor mandate)
             )
         , H.section_
             []
             [ H.h2_ [] [text "よくある場面"]
             , H.table_
                 []
                 [ H.tbody_
                     []
                     [ H.tr_ [] [H.th_ [] [text scene], H.td_ [] [text answer]]
                     | (scene, answer) <- scenes
                     ]
                 ]
             ]
         , H.section_
             []
             [ H.h2_ [] [text "国は経験から変わる"]
             , H.p_ [] [text "企業や国民の気質は、あなたの在任中に少しずつ変わります。平穏や低金利が長く続くと、企業は危険に慣れて、好況で羽目を外しやすくなります。危機を経験すると慎重になります。物価の乱れ、通貨危機、社会不安の傷は1〜2年で深まり、癒えるには8年ほどかかります。"]
             , H.p_ [] [text "変わる幅は、もとの性質の4分の1までです。大きな変化は、報道と事務局の報告で伝えられます。"]
             ]
         , H.section_
             []
             [ H.h2_ [] [text "教科書どおりとは限りません"]
             , H.p_ [] [text "ここに書いたのは一般論です。金利の効き方も、利子を受け取るのが誰かも、国によって違います。数字が思ったとおりに動かないときは、その国の事情を疑ってください。"]
             , H.p_ [] [text "「事務局の報告」に出る教科書の目安は、3%を基準に、インフレ率が目標の2%を1ポイント上回るごとに1.5〜2ポイント上げ、失業率が平常の5%を1ポイント上回るごとに0.5〜2ポイント下げた政策金利です。何をどれだけ重くみるかは経済学者の間でも分かれ、基準の3%も正確には分からないので、幅で示します。物価高と失業が重なると、幅は広がります。設定できる範囲を超えるときは、上限の20%か下限の−2%で示します。もとになる統計には遅れと誤差があり、借金や銀行、通貨のことは考えていません。"]
             , H.p_ [] [text "「裏側を見る」を押すと、その国の本当の性質、統計に出ない数字、別の政策をとった場合の経過が分かります。箱庭ではいつでも、シナリオでは終わった後に見られます。"]
             ]
         , H.button_ [HP.class_ "primary", HE.onClick (ReadGuide False)] [text "手引きを閉じる"]
         ]
  where
    mandate = c.mandate
    council =
      [ H.section_
          []
          [ H.h2_ [] [text "政府・中銀連絡会議"]
          , H.p_ [] [text "「連絡会議」では、財政について政府に要望を出せます。その代わりに政府も、年に1度の予算編成の前と、政権交代の直後に、金利などについて要求してくることがあります。"]
          , H.ul_
              []
              [ H.li_ [] [text "従う義務はありません。応じると政府への「貸し」ができ、要望が通りやすく、再任されやすくなります。断るとその逆です。総裁への信頼が厚いほど、断っても関係は悪くなりにくく、信頼が80点以上で独立性も疑われていなければ、政府も再任を止められません。"]
              , H.li_ [] [text "要望をたくさん聞いてもらうと、そのぶん「借り」が増えていきます。"]
              , H.li_ [] [text "経済の状況に逆らう要求に応じ、金利が教科書の目安の幅を外れると、「政府の言いなりだ」と見られ、独立性の評判が下がります。評判が低いと、再任されにくくなります。先を読んで動く人が多い国ほど、物価が目標に戻りにくくなります。"]
              , H.li_ [] [text "目安の幅の中でも、政府に「迎合した」のか「柔軟に対応した」のか、世論は割れます。統計で説明できない急な動きや、政府寄りの端の金利は疑われやすく、その後に物価高や失業がひどくなると、疑いが強まります。要求がなくても、政府の望む金利に寄せ続ければ同じです。要求をはっきり断っていれば疑われにくく、支持の厚い政府に合わせたときは大目に見られます。"]
              , H.li_ [] [text "応じると約束して、代わりに要望を通してもらう取引もできます。約束を破ると、関係も評判も大きく損ない、その政権とは二度と取引できません。"]
              , H.li_ [] [text "内閣支持率が高い政府の要求ほど、重く受け取られます。国が荒れていても、誕生したばかりの政権は支持が厚く、1年ほどで実情に見合う水準へ近づきます。"]
              , H.li_ [] [text "応じたかどうかは、期限までの期間の後半の平均で判断されます。最後だけ合わせても効きません。"]
              ]
          ]
      | mandate == CentralBankWithInfluence
      ]
    politics = case mandate of
      WholeGovernment -> []
      _ ->
        [ H.section_
            []
            [ H.h2_ [] [text "政権交代"]
            , H.p_ [] [text "2年に1度、選挙があります。社会が不安定なほど、また失業や物価高がひどいほど、政権は代わりやすくなります。新しい政府は、税率、支出、企業の投資への補助を変えます。"]
            , H.table_
                []
                [ H.tbody_
                    []
                    [ H.tr_ [] [H.th_ [] [text (partyName texts p)], H.td_ [] [text (partyStory texts p)]]
                    | p <- [minBound .. maxBound]
                    ]
                ]
            ]
        ]
    scenes =
      [ ("物価が高く、失業が少ない", "景気が熱くなりすぎています。利上げで冷まします。")
      , ("物価が低く、失業が多い", "景気が冷えています。利下げで支えます。金利が0%に近ければ、" <> (if trades c then "外貨買いや、" else "") <> "短い間のマイナス金利も使えます。国債の買い増しは、効果が小さめです。")
      , ("物価が高く、失業も多い", "資源高などでよく起きます。原因が一時的なら、待つのも選択肢です。")
      , ("預金の引き出しが広がった", "銀行の準備預金が足りなくなったら、緊急融資で支えます。落ち着いたら閉じます。")
      , ("企業の債務が多い", "急な利上げは倒産と銀行の危機を招きます。動かすなら少しずつにします。")
      ]
        <> (if trades c then currencyScenes else [])
    currencyScenes =
      [ ("通貨が急に売られた", "利上げと外貨売りで和らげられます。外貨準備を使い切ると投資家の不安がさらに増すので、外貨売りは短い間だけにします。")
      , ("外貨準備が尽きた", "利上げで物価と信用を立て直しながら、外貨を少しずつ買い戻します。")
      , ("通貨が高く、失業が多い", "利下げか、外貨買いで和らげます。")
      ]
    lever dial =
      H.article_
        [HP.class_ "lever"]
        ( [ H.h3_ [] [term (Instrument dial), text (raised dial)]
          , H.p_ [] [text (dialStory dial)]
          ]
            <> [ H.table_
                   [HP.class_ "influences"]
                   [ H.thead_
                       []
                       [H.tr_ [] [H.th_ [] [text x] | x <- ["", "標準的な経済学", "MMT"]]]
                   , H.tbody_
                       []
                       [ H.tr_
                           []
                           [ H.th_ [] [term (Figure i.on), H.small_ [] [text (delay i.after)]]
                           , H.td_ [] [text (towards i.standard)]
                           , H.td_ [] [text (towards i.mmt)]
                           ]
                       | i <- influences dial
                       ]
                   ]
               | not (null (influences dial))
               ]
        )
    towards x
      | abs x < 0.05 = "ほぼ変わらない"
      | otherwise = arrow (if x > 0 then Up else Down) <> " " <> signed 1 x
    raised = \case
      BankSupport -> "を増やすと"
      EmergencyLoans -> "を開くと"
      ForeignExchange -> "で、毎年GDPの1%にあたる外貨を買い続けると"
      dial
        | unitOf dial < 0 -> "を" <> fixed 0 (-(unitOf dial)) <> "ポイント下げると"
        | otherwise -> "を" <> fixed 0 (unitOf dial) <> "ポイント上げると"

arrow :: Direction -> MisoString
arrow = \case
  Up -> "↑"
  Down -> "↓"
  EitherWay -> "(国による)"

-- * During the game

playing
  :: Texts -> Theme -> Bool -> Pace -> Choice -> Session -> View context props
playing texts theme audible pace c s =
  H.main_
    [ HP.class_ "playing"
    , HP.data_ "moment" (momentKey (moment s))
    , HP.data_ "alarm" (alarmKey (max now.alarm now.debtAlarm))
    , HP.data_ "pane" (paneKey s.pane)
    , HP.data_ "sound" (if audible then "on" else "off")
    ]
    [ H.header_
        []
        ( [ H.h1_ [] [text (nationName texts c)]
          , H.p_ [HP.class_ "date"] [text (date now.time)]
          , H.p_ [HP.class_ "tenure"] [text (tenureLeft s.game)]
          , H.p_ [HP.class_ "status"] [text (momentName (moment s))]
          , H.p_
              [HP.class_ "mandate"]
              [text (mandateName texts c.mandate)]
          , toggle audible "音" (SetAudible (not audible))
          , themes theme
          , H.button_ [HE.onClick (ReadGuide True)] [text "手引き"]
          , H.button_ [HE.onClick Leave] [text "国を選び直す"]
          ]
            <> [H.button_ [HE.onClick (Peek True)] [text "裏側を見る"] | mayPeek c s]
        )
    , H.div_
        [HP.class_ "desk"]
        [ H.div_ [HP.class_ "front"] [press texts c.mandate s, panes (trades c) s]
        , H.section_ [HP.classList_ [("panel", True), ("long", c.mandate /= CentralBankOnly)]] (panel texts pace c s)
        , H.section_
            [HP.class_ "board"]
            [ briefing (trades c) c.mandate s
            , H.div_
                [HP.class_ "public"]
                [ standingWithPublic (isJust (currentTerm s.game) && not (isOver s.game)) s.game (reference s) now
                , stabilityMonitor ((setup s.game).scenario.regime) (reference s) reports
                ]
            , evidence
                Evidence
                  { trading = trades c
                  , precision = (setup s.game).precision
                  , lending = (standing s.game).policy.emergencyLending
                  , tab = s.tab
                  , pointedAt = s.pointedAt
                  , before = reference s
                  , reports
                  }
            ]
        ]
    ]
  where
    now = latestReport s.game
    reports = history s.game
    -- These keys are read by static/sound.mjs, static/scroll.mjs and static/style.css.
    paneKey = \case
      Deciding -> "deciding"
      Reading -> "reading"
      Charting -> "charting"
    momentKey = \case
      Passing -> "running"
      Meeting -> "meeting"
      Summoned -> "summoned"
      Shaken -> "incident"
      Alerted -> "alarm"
      Asked -> "offer"
      Honoured -> "farewell"
      Lost -> "over"
    alarmKey = \case
      Quiet -> "quiet"
      Warning -> "warning"
      Emergency -> "emergency"

-- | What to look at on a small screen. Large ones do not show these buttons.
panes :: Bool -> Session -> View context props
panes trading s =
  H.div_
    [HP.class_ "panes tabs", HP.role_ "group", HP.aria_ "label" "画面"]
    [ H.button_
        [ HP.aria_ "pressed" (if pane == s.pane then "true" else "false")
        , HE.onClick (ShowPane pane)
        ]
        (text (name pane) : mark (worst (contents pane)))
    | pane <- [minBound .. maxBound]
    ]
  where
    name = \case
      Deciding -> case phase s.game of
        Reappointed _ -> "任期"
        Over _ -> "結果"
        _ -> "会合"
      Reading -> "報告"
      Charting -> "グラフ"
    contents = \case
      Deciding -> []
      Reading -> [Activity, Money, Abroad, People]
      Charting -> [Assets, Details]
    worst tabs =
      maximum
        ( Normal
            : [ concern
                  (standing s.game).policy.emergencyLending
                  (latestReport s.game)
                  tab
              | tab <- tabsFor trading
              , tab `elem` tabs
              ]
        )

-- | Points out that something alarming is out of sight.
mark :: Verdict -> [View context props]
mark = \case
  Normal -> []
  verdict ->
    [ H.span_
        [ HP.class_ (if verdict == Alarming then "alarming" else "notable")
        , HP.role_ "img"
        , HP.aria_ "label" (if verdict == Alarming then "警戒" else "注意")
        ]
        [text (if verdict == Alarming then "■" else "▲")]
    ]

panel :: Texts -> Pace -> Choice -> Session -> [View context props]
panel texts pace c s = case phase s.game of
  InMeeting occasion ->
    ( let (title, story) =
            occasionWords
              texts
              (setup s.game).scenario
              (setup s.game).seed
              now.time
              governing
              occasion
       in [H.h2_ [] [text title], H.p_ [] [text story]]
    )
      <> [ H.p_
             [HP.role_ "status"]
             [text "前の版の記録なので、公表統計から国の状態を組み直しました。これまでの記録と少し食い違うことがあります。"]
         | s.rebuilt
         ]
      <> demanded
      <> dials True
      <> [ act $
             H.button_
               [HP.class_ "primary", HE.onClick Conclude]
               [text (if s.draft == standing s.game then "現状維持で進める" else "この内容で決定する")]
         ]
      <> timing
      <> government
      <> leaving
  Underway ->
    [ H.h2_ [] [text "政策を実施中"]
    , H.p_ [] [text ("次の定例会合まで、あと" <> weeks <> "週")]
    ]
      <> demanded
      <> dials False
      <> [act (H.button_ [HE.onClick CallMeeting] [text "時間を止めて臨時会合を開く"])]
      <> timing
      <> government
      <> leaving
  Reappointed _ ->
    [ H.h2_ [] [text (maybe "任期満了" (\n -> "第" <> ms n <> "期の任期が満了") (currentTerm s.game))]
    , H.p_ [] [text (offerStory texts c.mandate <> "この任期の成績は次のとおりです。")]
    , achievements (recordSince termStart (history s.game))
    , marks termStart
    , H.p_ [HP.class_ "question"] [text ("もう" <> ms yearsPerTerm <> "年、続投しますか?")]
    , H.button_ [HP.class_ "primary", HE.onClick (Answer True)] [text "続投する"]
    , H.button_ [HE.onClick (Answer False)] [text "退任する"]
    ]
  Over why ->
    [ H.article_
        [HP.classList_ [("downfall", True), ("farewell", why `elem` [Retired, Resigned])]]
        [ H.p_ [HP.class_ "edition"] [text ("号外 " <> date now.time)]
        , H.h2_ [] [text (endingTitle texts c.mandate why)]
        , H.p_ [] [text (endingStory texts c.mandate why)]
        ]
    , H.h3_ [] [text "在任中の成績"]
    , achievements (recordSince 0 (history s.game))
    , marks 0
    , naming texts c (fromMaybe "unfiled" s.file) s.label
    , H.button_ [HP.class_ "primary", HE.onClick (Peek True)] [text "経済の裏側を見る"]
    ]
      <> [ H.button_
             [HE.onClick Rewind]
             [text ("警告が出た時点(" <> date (latestReport g).time <> ")からやり直す")]
         | Just g <- [s.warned]
         , Defeated _ <- [why]
         ]
      <> [ H.button_ [HE.onClick Start] [text "同じ条件で最初からやり直す"]
         , H.button_ [HE.onClick Leave] [text "国を選び直す"]
         ]
  where
    now = latestReport s.game
    -- Stays on the screen, however many dials there are and wherever the player reads.
    act button = H.div_ [HP.class_ "act"] [button]
    marks start = reportCard (assess (since start (history s.game)))
    termStart =
      maybe 0 (\n -> fromIntegral ((n - 1) * yearsPerTerm)) (currentTerm s.game)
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
    -- What the government wants from the central bank.
    demanded =
      [ demandOf' texts s fresh d
      | Just d <- [relations s.game >>= (.demand)]
      , let fresh = isJust (freshDemand s.game)
      ]
    leaving =
      H.h3_ [] [text "進退"]
        : if s.doubting
          then
            [ H.p_ [HP.role_ "alert"] [text "辞任すると、この回はここで終わります。取り消せません。"]
            , H.div_
                [HP.class_ "choices"]
                [ H.button_ [HE.onClick Resign] [text "辞任する"]
                , H.button_ [HE.onClick (Doubt False)] [text "思いとどまる"]
                ]
            ]
          else [H.button_ [HE.onClick (Doubt True)] [text "総裁を辞任する"]]
    timing =
      [ H.h3_ [] [text "時間の進み方"]
      , switch
          "速さ"
          [ (speedName v, speedDetail v, v == pace.speed, SetSpeed v)
          | v <- [minBound .. maxBound]
          ]
      , switch
          "定例会合に出る"
          [ (cadenceName v, "", v == pace.cadence, SetCadence v)
          | v <- [minBound .. maxBound]
          ]
      , toggle pace.heedsIncidents "大きな出来事が起きたら止まる" (HeedIncidents (not pace.heedsIncidents))
      , naming texts c (fromMaybe "unfiled" s.file) s.label
      ]
    dials open =
      [setting d | d <- dialsFor (trades c) c.mandate, not (isSpecial d)]
        <> [ H.details_
               (HP.class_ "special" : [HP.open_ True | shortOfReserves now || any touched specials])
               (H.summary_ [] [text "銀行に対する手段"] : map setting specials)
           ]
        <> ( if null requests
               then []
               else
                 [ H.h3_ [] [text "政府への要望"]
                 , H.p_ [HP.class_ "hint"] [text ("到達してほしい水準を伝えます。一度伝えれば、取り下げるまで有効です。いまの信頼なら、政府は自分の考えとの差の" <> percent 0 (persuasion (prospective s) now.trust) <> "を、半年ほどかけて埋めます。")]
                 ]
                   <> map (request open) requests
           )
      where
        specials = filter isSpecial (dialsFor (trades c) c.mandate)
        requests = requestsFor c.mandate
        setting d = knob open (rangeOf d) (dialValue d) d
        touched d = reading d (inForce s.game) /= reading d (customary s.game)
    government = case c.mandate of
      WholeGovernment -> []
      _ ->
        [ H.h3_ [] [text "政府が決めていること"]
        , facts
            [ ("政権", maybe "" (partyName texts) governing)
            , ("政府支出", "平時のGDPの" <> percent 1 now.spendingShare)
            , ("税率", percent 1 now.taxRate)
            , ("現金給付", if payments > 0 then "GDP比で年" <> percent 1 payments else "なし")
            , ("企業の投資", investment)
            ]
        ]
    payments = now.workerRelief + now.ownerRelief
    investment
      | support > 0 = "費用の" <> percent 1 support <> "を補助"
      | support < 0 = "費用の" <> percent 1 (-support) <> "を課税"
      | otherwise = "補助も課税もなし"
      where
        support = now.investmentSupport
    governing = rulers s.game :: Maybe Party

    request open dial =
      H.div_
        [ HP.classList_
            [("dial", True), ("request", True), ("changed", before /= after)]
        ]
        ( [ H.div_
              [HP.class_ "setting"]
              ( [ term (Instrument dial)
                , H.output_ [] [text (maybe "" (("いま " <>) . dialValue dial) current)]
                ]
                  <> [ H.input_
                         [ HP.type_ "range"
                         , HP.aria_ "label" (dialName dial <> "の要望")
                         , HP.min_ (fixed 2 range.lowest)
                         , HP.max_ (fixed 2 range.highest)
                         , HP.step_ (fixed 2 range.notch)
                         , HP.value_ (fixed 2 level)
                         , HE.onInput \typed -> Ask dial (Just (fromMaybe level (readMaybe (fromMisoString typed))))
                         ]
                     | open
                     , Just level <- [after]
                     ]
              )
          , H.p_ [HP.class_ "wish"] [text (maybe "政府に任せる" ((<> "にしてほしい") . dialValue dial) after)]
          ]
            <> [ toggle
                   (isJust after)
                   "要望を出す"
                   (Ask dial (if isJust after then Nothing else Just start))
               | open
               ]
            <> [H.small_ [] [text (requestHelp dial)] | isJust after]
            <> [ expectation dial (fromMaybe usual current) level
               | before /= after
               , Just level <- [after]
               ]
        )
      where
        before = asked dial (standing s.game)
        after = asked dial s.draft
        usual = reading dial (customary s.game)
        range = askingRange dial usual
        current = case dial of
          Spending -> Just (100 * now.spendingShare)
          Tax -> Just (100 * now.taxRate)
          _ -> Nothing
        -- Start from the present level, so that a new request changes nothing yet.
        start =
          max
            range.lowest
            (min range.highest (nearest (fromMaybe usual current)))
        nearest x = range.notch * fromIntegral (round (x / range.notch) :: Int)

    expectation dial before after
      | abs (before - after) < 0.25 || null (influences dial) = text ""
      | otherwise =
          H.p_
            [HP.class_ "expected"]
            ( text "一般には"
                : [ H.span_
                      []
                      [ text
                          ( statisticName i.on
                              <> arrow (direction dial before after i)
                          )
                      ]
                  | i <- influences dial
                  ]
            )

    knob open range shownAs dial =
      H.div_
        [HP.classList_ [("dial", True), ("changed", before /= after)]]
        ( [ H.div_
              [HP.class_ "setting"]
              [ term (Instrument dial)
              , H.output_
                  []
                  [ text $
                      if before == after
                        then shownAs after
                        else shownAs before <> " → " <> shownAs after
                  ]
              , H.input_ $
                  [ HP.type_ "range"
                  , HP.aria_ "label" (dialName dial)
                  , HP.min_ (fixed 2 range.lowest)
                  , HP.max_ (fixed 2 range.highest)
                  , HP.step_ (fixed 2 range.notch)
                  , HP.value_ (fixed 2 after)
                  , HE.onInput \typed -> maybe (Turn dial after) (Turn dial) (readMaybe (fromMisoString typed))
                  ]
                    <> [HP.disabled_ | not open]
              ]
          , H.div_
              [HP.class_ "zero"]
              [ H.span_
                  [ CSS.style_
                      [ CSS.left
                          ( fixed
                              2
                              (100 * range.lowest / (range.lowest - range.highest))
                              <> "%"
                          )
                      ]
                  ]
                  [text "0"]
              | range.lowest < 0
              ]
          , H.small_ [] [text (dialHelp dial)]
          ]
            <> [ expectation dial before after
               | before /= after
               , dial /= ReserveInterest || caution == Nothing
               ]
            <> [ H.p_ [HP.class_ "expected"] [text note]
               | Just note <- [caution]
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
               , Just p <- [awaitingApproval s.game]
               ]
        )
      where
        caution = dialCaution s.draft dial
        before = reading dial (standing s.game)
        after = reading dial s.draft

-- | Whether economists differ in this game. In older ones they do not.
debated :: Session -> Bool
debated s = (setup s.game).scenario.debatable

-- | The relations as they will be if the player decides like this.
prospective :: Session -> Rapport
prospective s =
  between
    { pledged = between.pledged || (bargainOffered s && s.draft.appeal.pledging)
    }
  where
    between = rapport s.game

{- | A demand of the government: all about it when it has just been made, and a reminder with
the progress after that.
-}
demandOf' :: Texts -> Session -> Bool -> Demand -> View context props
demandOf' texts s fresh d =
  H.section_
    [HP.class_ "council"]
    $ if fresh
      then
        [ H.h3_ [] [text ("要求: " <> claimName texts d.claim)]
        , H.blockquote_ [] [text ("「" <> claimStory texts d <> "」")]
        , H.p_ [] [text (left <> "です。応じたかどうかは、" <> halfway <> "の平均で決まります。")]
        , H.p_ [] [text warning]
        , progress
        ]
          <> bargain
      else
        [ H.p_
            []
            [ H.b_ [] [text ("政府の要求: " <> claimName texts d.claim)]
            , text ("(" <> shownAs d.level <> "、" <> left <> ")")
            ]
        , progress
        ]
          <> [H.p_ [] [text "応じると約束しています。破ると、関係と評判を大きく損ないます。"] | d.promised]
  where
    now = latestReport s.game
    shownAs = dialValue (dialOf d.claim) . (100 *)
    left = timeLeft (elapsed s.game) d.due
    halfway = case monthsUntil (elapsed s.game) ((d.since + d.due) `div` 2) of
      0 -> "これから期限まで"
      n -> ms n <> "か月後から期限まで"
    warning =
      "事務局: "
        <> maybe
          "銀行についての要求なので、応じても独立性の評判には響きません。"
          (counselStory d.claim)
          ( counsel
              (textbookRates (debated s) now)
              ( if (setup s.game).scenario.gossiping
                  then Just (bookRate now.inflation now.unemployment)
                  else Nothing
              )
              d
              s.draft.policy
          )
    met = compliance d (settingOf d.claim s.draft.policy)
    progress =
      H.div_
        [HP.class_ "progress"]
        [ H.small_ [] [text ("いまの設定での達成度 " <> percent 0 met)]
        , H.div_
            [HP.class_ "track", HP.role_ "presentation"]
            [H.div_ [CSS.style_ [CSS.width (fixed 0 (100 * met) <> "%")]] []]
        ]
    bargain
      | bargainOffered s =
          [ H.h4_ [] [text "取引"]
          , H.p_
              []
              [ text
                  ( "応じると約束すれば、期限までは要望の通る割合が"
                      <> percent 0 (chance False)
                      <> "から"
                      <> percent 0 (chance True)
                      <> "に上がり、弱った銀行への公的資金も急がれます。半分も応じなければ、約束を破ったことになります。"
                  )
              ]
          , switch
              "約束"
              [ ("約束しない", "", not s.draft.appeal.pledging, Pledge False)
              , ("約束する", "", s.draft.appeal.pledging, Pledge True)
              ]
          ]
      | maybe False (.spurned) (relations s.game) =
          [H.p_ [] [text "前に約束を破られたため、この政権は取引に応じません。"]]
      | otherwise =
          [H.p_ [] [text "政府への要望が今と1ポイント以上離れているか、銀行が弱っていれば、引き換えに取引を持ちかけられます。"]]
    chance pledged = persuasion (rapport s.game){pledged} now.trust

-- | How a period in office went.
achievements :: Record -> View context props
achievements r =
  facts
    [ ("平均のインフレ率", fixed 1 r.averageInflation <> "%")
    , ("平均の失業率", fixed 1 r.averageUnemployment <> "%")
    , ("総裁への信頼", change Trust "点")
    , ("企業の債務", change FirmDebt "%")
    , ("安定度が70%を割った期間", if r.tenseYears > 0 then duration r.tenseYears else "なし")
    ]
  where
    change statistic unit =
      fixed 0 (measure statistic r.before)
        <> " → "
        <> fixed 0 (measure statistic r.after)
        <> unit

-- | The four fields of the assessment, which are never added up.
reportCard :: [Mark] -> View context props
reportCard marks =
  H.dl_
    [HP.class_ "marks"]
    [ H.div_
        []
        [ H.dt_ [] [text (fieldName m.field)]
        , H.dd_ [] [H.b_ [HP.class_ (if m.grade == Poor then "poor" else "")] [text (gradeName m.grade)], H.small_ [] [text (evidenceOf m)]]
        ]
    | m <- marks
    ]

isOver :: Game -> Bool
isOver g = case phase g of
  Over _ -> True
  _ -> False

tenureLeft :: Game -> MisoString
tenureLeft g = case (currentTerm g, ticksUntilTermEnds g) of
  (Just n, Just ticks) ->
    "第"
      <> ms n
      <> "期"
      <> ( if ticks > 0
             then
               "(残り"
                 <> duration (fromIntegral ticks / fromIntegral stepsPerYear)
                 <> ")"
             else "(満了)"
         )
  _ -> "任期なし"

-- | A row of buttons, of which one is pressed.
switch
  :: MisoString
  -> [(MisoString, MisoString, Bool, Message)]
  -> View context props
switch label options =
  H.div_
    [HP.class_ "switch", HP.role_ "group", HP.aria_ "label" label]
    [ H.small_ [] [text label]
    , H.div_
        []
        [ H.button_
            [HP.aria_ "pressed" (if on then "true" else "false"), HE.onClick message]
            ([text name] <> [H.small_ [] [text detail] | detail /= ""])
        | (name, detail, on, message) <- options
        ]
    ]

-- * Statistics

-- | What the staff reports: how the most important figures compare with the usual ones.
briefing :: Bool -> Mandate -> Session -> View context props
briefing trading mandate s =
  H.section_
    [HP.class_ "briefing"]
    $ [ H.h3_
          []
          [ text "事務局の報告"
          , H.small_ [] [text ("( )内は" <> origin <> "からの変化。" <> caveat)]
          ]
      , H.div_
          [HP.classList_ [("findings", True), ("trading", trading)]]
          (map finding (findings now <> (if trading then foreignFindings now else [])))
      , H.p_
          [HP.class_ "advice"]
          [ H.b_ [] [text ("政策金利は、教科書の目安では" <> guided)]
          , text
              ( "("
                  <> beyond
                  <> "いまは"
                  <> percent 2 (standing s.game).policy.policyRate
                  <> ")。"
                  <> advice mandate (advise dials wanted (standing s.game) now)
              )
          , H.small_
              []
              [ text
                  ( ( case lean now of
                        PricesHigh | several -> "物価を重くみるほど高め、雇用を重くみるほど低めです。"
                        PricesLow | several -> "雇用を重くみるほど高め、物価を重くみるほど低めです。"
                        _ -> ""
                    )
                      <> "目安は物価と失業だけから決まり、借金や"
                      <> (if trading then "銀行、通貨" else "銀行")
                      <> "のことは考えていません。"
                  )
              ]
          ]
      ]
      <> [ H.p_
             [HP.classList_ [("urgent", strain == Severe)]]
             [text (icon (gravity strain) <> strainStory lending now strain)]
         | Just strain <- [reserveStrain lending now]
         ]
      <> [ H.p_
             []
             [ text
                 "▲ 銀行の自己資本が減っています。マイナス金利は銀行の利ざやを削るので、このまま続けると貸し渋りを招きます。0%以上に戻すことを考える場面です。"
             ]
         | marginsSqueezed now
         ]
      <> [ H.p_
             []
             [ text
                 ( icon (maximum (fmap (.verdict) found))
                     <> swingStory now side found
                 )
             ]
         | (side, found) <- marketSwings now
         ]
      <> [ H.p_ [] [text (habitStory habit stronger)]
         | (habit, stronger) <- noticedLately now (news s.game)
         ]
      <> [ H.p_
             [HP.classList_ [("urgent", now.debtAlarm == Emergency)]]
             [text (debtStory mandate now)]
         | measure DebtCredit now < 90
         ]
  where
    now = latestReport s.game
    old = reference s
    (guided, beyond)
      | several = (rates guides, "")
      | wanted.lower > guides.lower = ("上限の" <> percent 0 guides.upper, formula)
      | wanted.upper < guides.upper = ("下限の" <> percent 0 guides.lower, formula)
      | otherwise = (rates guides, "")
    formula = "計算では" <> rates wanted <> "。"
    rates x
      | percent 1 x.lower == percent 1 x.upper = percent 1 x.lower
      | otherwise = fixed 1 (100 * x.lower) <> "〜" <> percent 1 x.upper
    wanted = textbookRates (debated s) now
    guides = attainableBand wanted
    several = guides.lower < guides.upper
    lending = (standing s.game).policy.emergencyLending
    dials = dialsFor trading mandate <> requestsFor mandate
    gravity = \case
      Slight -> Notable
      Supported -> Normal
      Severe -> Alarming
    caveat
      | (setup s.game).precision == Surveyed =
          "インフレ率と失業率は1か月前、GDPとそれに対する比率は3か月前までの速報で、あとで改定されます。"
      | otherwise = ""
    origin = if s.lastDecision == Nothing then "1年前" else "前回の決定"
    finding f =
      H.div_
        [HP.class_ (mood f.verdict)]
        [ H.p_
            [HP.class_ "subject"]
            [term (Figure f.statistic), H.small_ [] [text (guideline f.statistic)]]
        , H.p_
            [HP.class_ "value"]
            [ text (fixed 1 (measure f.statistic now) <> (if f.statistic == ExchangeRate then "" else "%"))
            , H.small_ [] [text (difference f.statistic old now)]
            ]
        , H.p_ [HP.class_ "remark"] [text (icon f.verdict <> remark f)]
        ]
    mood = \case
      Normal -> "normal"
      Notable -> "notable"
      Alarming -> "alarming"

difference :: Statistic -> Report -> Report -> MisoString
difference statistic old new =
  "(" <> signed 1 (measure statistic new - measure statistic old) <> ")"

-- | The trust in the governor, as points in the three fields that make it up.
standingWithPublic :: Bool -> Game -> Report -> Report -> View context props
standingWithPublic termed g old now =
  H.section_
    [HP.class_ "trust"]
    $ [ H.h3_
          []
          [ term (Figure Trust)
          , H.b_ [] [text (fixed 0 (measure Trust now))]
          , H.small_ [] [text ("/ 100点 " <> difference Trust old now)]
          ]
      , H.ul_
          [HP.class_ "legend"]
          [ H.li_
              []
              [ term (Figure field)
              , H.b_ [] [text (fixed 0 (measure field now))]
              , H.small_ [] [text ("/ " <> fixed 0 (100 * full) <> " " <> difference field old now)]
              ]
          | (field, full) <- fields
          ]
      , H.div_
          [HP.class_ "fields", HP.role_ "presentation"]
          [ H.div_
              [HP.class_ "track"]
              [ H.div_
                  [CSS.style_ [CSS.width (fixed 1 (measure field now / full) <> "%")]]
                  []
              ]
          | (field, full) <- fields
          ]
      ]
      <> [ H.p_ [HP.class_ "renewal"] [text renewal]
         | termed
         ]
      <> [ H.dl_
             [HP.class_ "relations"]
             [ H.div_
                 [HP.title_ hint]
                 [H.dt_ [] [text name], H.dd_ [] [text value]]
             | (name, value, hint) <-
                 [ ("政府との貸し借り", debtOfHonour r.favour, "要求に応じると貸しが増え、要望を聞いてもらうと借りが増えます。放っておくと、少しずつ忘れられます。要望の通りやすさと再任に響きます。")
                 , ("独立性の評判", percent 0 r.independence, if isJust r.rumour then "政府に合わせたと見られると下がり、数年かけて戻ります。低いと、再任されにくくなり、物価の目標も信じられにくくなります。" else "経済の状況に逆らって政府に従うと下がり、数年かけて戻ります。低いと、物価の目標が信じられにくくなります。")
                 , ("内閣支持率", maybe "—" (percent 0) now.approval, "支持の厚い政府ほど、要求を断ったときも応じたときも、関係が大きく動きます。政権が代わった直後は期待で高く、1年ほどで、物価や雇用に見合う水準へ近づきます。")
                 ]
                   <> [ ( "世論の見方"
                        , opinion x
                        , "あなたの政策を「政府への迎合」とみる人と「柔軟な対応」とみる人の割合です。要求への応じ方、いまの金利、その後の物価や失業、総裁への信頼で変わり、日々揺れます。迎合とみる人が3割を超えると、独立性の評判が下がります。"
                        )
                      | Just x <- [r.rumour]
                      ]
             ]
         | Just r <- [relations g]
         ]
  where
    fields =
      [ (TrustInPrices, priceWeight)
      , (TrustInJobs, jobWeight)
      , (TrustInFinance, financeWeight)
      ]
    chance = renewalChance (rapport g) now
    swayed = chance - renewalChance unattached now
    renewal
      | now.alarm == Emergency = "非常事態の間に任期が終わると、再任されません。"
      | chance >= 1 = "いま任期が終われば、必ず再任を打診されます。"
      | otherwise =
          "いま任期が終わった場合、再任を打診される確率は" <> percent 0 chance <> "です" <> sway <> "。"

    sway
      | abs swayed < 0.005 = ""
      | otherwise =
          ( if maybe False (isJust . (.rumour)) (relations g)
              then "(うち政府との関係と独立性の評判が"
              else "(うち政府との関係が"
          )
            <> signed 0 (100 * swayed)
            <> "ポイント)"

-- | How people read the policy of the governor.
opinion :: Rumour -> MisoString
opinion x
  | x.stake < 0.1 = "話題になっていない"
  | otherwise =
      "迎合 " <> percent 0 x.doubters <> " / 柔軟 " <> percent 0 (1 - x.doubters)

-- | What the government owes the governor, in points.
debtOfHonour :: Double -> MisoString
debtOfHonour x
  | fixed 0 (100 * x) == "0" = "なし"
  | x > 0 = "貸し " <> fixed 0 (100 * x)
  | otherwise = "借り " <> fixed 0 (-(100 * x))

{- | How much stability is left, as a bar that is full at 100% and shrinks, and what
took the rest. The marks are the levels at which the game stops and the regime falls.
-}
stabilityMonitor :: Regime -> Report -> NonEmpty Report -> View context props
stabilityMonitor regime old reports =
  H.section_
    [HP.class_ ("stability " <> mood)]
    [ H.h3_
        []
        [ term (Figure Stability)
        , H.b_ [] [text (fixed 0 level <> "%")]
        , H.small_ [] [text (difference Stability old now)]
        , H.span_ [HP.class_ "mood"] [text (symbol <> alarmName now.alarm)]
        ]
    , H.div_
        []
        [ H.ul_
            [HP.class_ "legend"]
            [ H.li_
                []
                [ term (Figure cause)
                , H.b_ [] [text (signed 0 (-(measure cause now)))]
                ]
            | cause <- [UnrestOverBanks, UnrestOverPrices, UnrestOverJobs]
            ]
        , H.div_
            [HP.class_ "track", HP.role_ "presentation"]
            [H.div_ [CSS.style_ [CSS.width (fixed 1 level <> "%")]] []]
        , H.div_
            [HP.class_ "scale"]
            [H.small_ [] [text x] | x <- [end <> " 0%", "非常事態 40%", "警告 70%", "100%"]]
        ]
    , H.p_ [HP.class_ "outlook"] [text prospect]
    ]
  where
    now = NonEmpty.head reports
    level = measure Stability now
    end = case regime of
      Overthrowable -> "体制崩壊"
      Unshakeable -> "限界"
    prospect = case stirring reports of
      ([], _)
        | level > 99.5 -> "貸し渋り、10%を超える物価の変動、15%を超える失業で下がります。"
        | otherwise -> "危機のない状態が続けば、数年かけて戻っていきます。"
      (growing, pace) ->
        joined (map statisticName growing)
          <> "が安定を損なっています(この1か月で"
          <> signed 1 pace
          <> "ポイント)。"
    joined = \case
      [] -> ""
      [x] -> x
      x : xs -> x <> "と" <> joined xs
    (mood, symbol) = case now.alarm of
      Quiet -> ("quiet", "○ ")
      Warning -> ("warning", "▲ ")
      Emergency -> ("emergency", "■ ")

conditions :: Bool -> Report -> Report -> View context props
conditions trading old now =
  H.dl_
    [HP.class_ "conditions"]
    $ [ figure PublicStake 1 "%"
      , figure LongRate 1 "%"
      , figure LoanRate 1 "%"
      , figure Deficit 1 "%"
      , figure PublicInterest 1 "%"
      , figure BondShare 0 "%"
      , figure ReserveCover 1 "%"
      , entry [] LendingMood lending ""
      ]
      <> [figure CurrentAccount 1 "%" | trading]
  where
    figure statistic digits unit =
      entry
        []
        (Figure statistic)
        (fixed digits (measure statistic now) <> unit)
        (difference statistic old now)
    entry attributes subject content change =
      H.div_
        attributes
        [ H.dt_ [] [term subject]
        , H.dd_ [] [text content, H.small_ [] [text change]]
        ]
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

-- | How serious a verdict is, told by shape and not only by colour.
icon :: Verdict -> MisoString
icon = \case Normal -> "○ "; Notable -> "▲ "; Alarming -> "■ "

data Evidence = Evidence
  { trading :: !Bool
  , precision :: !Precision
  , lending :: !Double
    -- ^ How readily the central bank lends to banks in need.
  , tab :: !Tab
  , pointedAt :: !(Maybe Double)
  , before :: !Report
    -- ^ What to compare the latest report with.
  , reports :: !(NonEmpty Report)
  }

-- | The charts and the detailed figures, one tab at a time.
evidence :: Evidence -> View context props
evidence x =
  H.section_
    [HP.class_ "evidence"]
    ( H.div_
        [HP.class_ "tabs", HP.role_ "group", HP.aria_ "label" "グラフと数字"]
        [ H.button_
            [ HP.aria_ "pressed" (if tab == x.tab then "true" else "false")
            , HE.onClick (ShowTab tab)
            ]
            (text (tabName tab) : mark (concern x.lending now tab))
        | tab <- tabsFor x.trading
        ]
        : [ H.div_
              [HP.class_ "charts", HE.onPointerLeave (const (PointAt Nothing))]
              (map (chartWith warning (.time) 10 x.reports x.pointedAt) shown)
          | not (null shown)
          ]
          <> [ conditions x.trading x.before now
             | x.tab `elem` [Details, Everything]
             ]
          <> [ table x.trading x.precision (toList x.reports)
             | x.tab `elem` [Details, Everything]
             ]
    )
  where
    now = NonEmpty.head x.reports
    -- Shows which charts are the reason for the mark of a tab.
    warning c =
      mark $
        maximum
          ( Normal
              : [ concernAbout now statistic
                | Series{subject = Explained (Figure statistic)} <- c.series
                ]
          )
    shown =
      [ c
      | (tab, c) <- charts x.trading (isJust now.approval) x.precision
      , x.tab `elem` [tab, Everything]
      ]

-- | The arguments are whether the country trades, and whether the polls ask about the
-- government.
charts :: Bool -> Bool -> Precision -> [(Tab, Chart Report)]
charts trading polling precision =
  zip [Activity, Activity, Money, Money, Money, People, People] domestic
    <> map (Assets,) assetCharts
    <> [(People, support) | polling]
    <> (if trading then map (Abroad,) foreignCharts else [])
  where
    support =
      Chart
        { title = "内閣支持率"
        , unit = "%"
        , series =
            [Series (Explained CabinetApproval) (fmap (100 *) . (.approval)) 0]
        , reference = Just (60, "平時の水準")
        , atLeast = (0, 80)
        }
    domestic =
      [ Chart
          { title = "物価と金利"
          , unit = "%"
          , series =
              [ figure Inflation
              , Series (Explained (Instrument PolicyRate)) (Just . (100 *) . (.policyRate)) 0
              ]
          , reference = Just (2, "物価目標 2%")
          , atLeast = (0, 6)
          }
      , Chart
          { title = "雇用と生産"
          , unit = "%"
          , series =
              [ figure Unemployment
              , figure OutputGap
              ]
          , reference = Nothing
          , atLeast = (-4, 8)
          }
      , Chart
          { title = "債務(GDP比)"
          , unit = "%"
          , series =
              [ figure PublicDebt
              , figure FirmDebt
              ]
          , reference = Nothing
          , atLeast = (0, 100)
          }
      , Chart
          { title = "国債の信用"
          , unit = "%"
          , series = [figure DebtCredit]
          , reference = Just (70, "ここを割ると警告")
          , atLeast = (0, 100)
          }
      , Chart
          { title = "銀行の体力"
          , unit = "%"
          , series = [figure CapitalAdequacy]
          , reference = Just (7, "これを割ると貸し渋り")
          , atLeast = (0, 12)
          }
      , Chart
          { title = "信頼と社会の安定度"
          , unit = "点"
          , series = [figure Trust, figure Stability]
          , reference = Just (70, "安定度がここを割ると警告")
          , atLeast = (0, 100)
          }
      , Chart
          { title = "労働者の取り分"
          , unit = "%"
          , series = [figure WorkerIncome, figure WorkerWealth]
          , reference = Nothing
          , atLeast = (0, 100)
          }
      ]
    assetCharts =
      [ Chart
          { title
          , unit = ""
          , series = [figure statistic]
          , reference = Just (100, "最初の水準")
          , atLeast = (60, 160)
          }
      | (title, statistic) <-
          [("株価指数", SharePrices), ("地価指数", LandPrices)]
      ]
    foreignCharts =
      [ Chart
          { title = "為替レート"
          , unit = ""
          , series = [figure ExchangeRate]
          , reference = Just (100, "平常。上に行くほど通貨安")
          , atLeast = (80, 120)
          }
      , Chart
          { title = "外国とのお金の出入り(GDP比)"
          , unit = "%"
          , series = [figure ForeignReserves, figure CurrentAccount]
          , reference = Nothing
          , atLeast = (-2, 16)
          }
      ]
    figure statistic =
      Series
        (Explained (Figure statistic))
        (Just . measure statistic)
        (delayOf precision statistic)

-- | The front page in one line, with the older headlines behind a button.
press :: Texts -> Mandate -> Session -> View context props
press texts mandate s =
  H.section_
    [HP.class_ "press"]
    ( H.h3_ [] [text "報道"]
        : case front of
          Final t why ->
            H.p_
              [HP.class_ "lead", HP.title_ (finalHeadline texts mandate why)]
              (arriving t (finalHeadline texts mandate why))
          Newsworthy n ->
            H.p_
              ( HP.class_ "lead"
                  : HP.title_ (headline texts (setup s.game).seed n.event)
                  : pointing n
              )
              (arriving n.time (headline texts (setup s.game).seed n.event))
          Pastime t issue ->
            H.p_
              [HP.class_ "lead"]
              (arriving t (pastime texts.pastimes seed issue))
        : [ H.details_
              []
              [ H.summary_ [] [text "過去の報道"]
              , H.ol_
                  [HP.tabindex_ "0"]
                  [H.li_ (pointing n) (article n) | n <- others]
              ]
          | not (null others)
          ]
    )
  where
    others = [n | n <- recent, front /= Newsworthy n]
    recent = take 30 (news s.game)
    front = lead ending (latestReport s.game) recent
    ending = case phase s.game of
      Over why -> Just why
      _ -> Nothing
    Seed seed = (setup s.game).seed
    -- With a new key the page makes a new element, whose animation starts afresh.
    arriving t words' =
      [ H.time_ [] [text (date t)]
      , H.span_ [Miso.key_ (date t <> words')] [text words']
      ]
    article n =
      [ H.time_ [] [text (date n.time)]
      , text (headline texts (setup s.game).seed n.event)
      ]
    pointing n =
      [ HE.onPointerOver (const (PointAt (Just n.time)))
      , HE.onPointerLeave (const (PointAt Nothing))
      ]

-- | The numbers behind the charts, one row per quarter.
table :: Bool -> Precision -> [Report] -> View context props
table trading precision reports =
  H.div_
    [HP.class_ "table", HP.tabindex_ "0"]
    [ H.h3_ [] [text "四半期ごとの推移"]
    , H.table_
        []
        [ H.thead_ [] [H.tr_ [] (H.th_ [] [text "時期"] : [H.th_ [] [text (labelText s.subject)] | s <- columns])]
        , H.tbody_
            []
            [ H.tr_ [] (H.th_ [] [text (date x.time)] : [H.td_ [] [text (entry s x)] | s <- columns])
            | x <- take 40 (filter quarterly reports)
            ]
        ]
    ]
  where
    columns =
      concatMap
        ((.series) . snd)
        (charts trading (any (isJust . (.approval)) (take 1 reports)) precision)
    now = maximum (map (.time) (take 1 reports))
    entry s x
      | x.time > now - fromIntegral s.delay / fromIntegral stepsPerYear + 1e-9 =
          "未公表"
      | otherwise = maybe "" (fixed 1) (s.value x)
    quarterly x =
      round (x.time * fromIntegral stepsPerYear) `mod` (stepsPerYear `div` 4)
        == 0
