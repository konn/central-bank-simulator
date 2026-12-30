{- | The hidden nature of a country, told by what is different from the standard world
(docs/DESIGN.md §8.3). Only spoiler mode may show it.

The standard world has the usual coefficients, and its people follow standard economics to the
letter (@leaning 1@). It is not the ordinary country of the sandbox, whose economics the
player chooses.

The figures in the texts are the direct effects in the equations of "CentralBank.Economy.Dynamics",
before anybody reacts to them.
-}
module CentralBank.Web.Traits (Trait (..), traitsOf) where

import Miso.String (MisoString)

import CentralBank.Disturbance (SupplyShock (..))
import CentralBank.Economy.Dynamics (Habits, shaped)
import CentralBank.Economy.Params
import CentralBank.Fiscal (Authority (..), Temperament (..), moderate)
import CentralBank.Simulation (Scenario (..))
import CentralBank.Web.View.Words

data Trait = Trait
  { name :: !MisoString
  , here, usual :: !MisoString
  , nowadays :: !(Maybe MisoString)
    -- ^ What experience has made of it, if that shows (docs/DESIGN.md §5.20).
  , contrast :: !(Maybe MisoString)
    -- ^ What is different from the standard world, unless they are about the same.
  , meaning :: !MisoString
    -- ^ What the figure means in any country.
  }
  deriving (Show, Eq)

traitsOf :: Habits -> Scenario -> [Trait]
traitsOf habits world = economy habits world <> politics world <> scarcity world

economy :: Habits -> Scenario -> [Trait]
economy habits world =
  [ number
      2
      "投資の金利への反応"
      (.investmentRateSensitivity)
      ( \x ->
          versus "貸出金利が1ポイント上がると、企業の投資は" (percent 1 . investing) "減ります" x
            <> if more x
              then "利上げがよく効き、上げすぎると不況になりやすい国です。"
              else "利上げしても投資が落ちにくく、景気を冷ますには大きめに上げる必要があります。"
      )
      "大きいほど、利上げで企業の投資が減る。小さい国では金利が効きにくい。"
  , number
      2
      "消費の金利への反応"
      (.consumptionRateSensitivity)
      ( \x ->
          versus "金利が1ポイント上がると、家計の買い物は" (percent 2 . (0.01 *)) "減ります" x
            <> if more x
              then "利上げが家計に響きやすい国です。"
              else "利上げが家計に響きにくい国です。"
      )
      "大きいほど、利上げで家計が買い物を控える。"
  , share
      "労働者が持つ国債"
      (.workerBondShare)
      ( \x ->
          versus "家計が受け取る国債の利子のうち、労働者に渡るのは" (percent 0) "です" x
            <> if more x
              then "利上げで増えた利子が買い物に回るので、引き締めの効き目が弱まります。"
              else "利上げで増えた利子は資産層に集まり、買い物に回りにくくなります。"
      )
      "家計が持つ国債のうちの割合。高いほど、利上げで増えた利子が買い物に回り、引き締めが弱まる。"
  , share
      "労働者が持つ預金"
      (.workerDepositShare)
      ( \x ->
          versus "預金の利子のうち、労働者に渡るのは" (percent 0) "です" x
            <> if more x
              then "利上げの恩恵が広く行き渡ります。"
              else "利上げの恩恵は資産層に偏ります。"
      )
      "高いほど、預金の利子が広く行き渡る。"
  , number 3 "資産から使う割合(労働者)" (.workerWealthSpending) (spending "労働者") wealthMeaning
  , number 3 "資産から使う割合(資産層)" (.ownerWealthSpending) (spending "資産層") wealthMeaning
  , number
      2
      "投資の利益への反応"
      (.investmentProfitSensitivity)
      ( \x ->
          "もうけが増えたとき、企業が投資を増やす幅は"
            <> times x
            <> if more x
              then "好況も不況も大きくなりやすい国です。"
              else "もうけが変わっても投資はあまり動かず、景気の波が穏やかです。"
      )
      "大きいほど、もうかると投資が増え、景気の波が大きくなる。"
  , number
      2
      "投資の稼働率への反応"
      (.investmentUtilisationSensitivity)
      ( \x ->
          "設備が忙しくなったとき、企業が投資を増やす幅は"
            <> times x
            <> if more x
              then "売れ行きの変化が投資で増幅されます。"
              else "売れ行きが変わっても、投資はあまり動きません。"
      )
      "大きいほど、設備が忙しくなると投資が増える。"
  , number
      3
      "投資の強気への反応"
      (.investmentConfidenceSensitivity)
      ( \x ->
          "強気や弱気が企業の投資を動かす力は"
            <> times x
            <> if more x
              then "楽観で過熱しやすく、悲観で冷え込みやすい国です。"
              else "気分が変わっても、投資はあまり振り回されません。"
      )
      "大きいほど、楽観と悲観が投資を振り回す。"
  , number 2 "利益が生む強気" (.confidenceProfitWeight) (optimism "もうけが増えた") boomMeaning
  , number 2 "忙しさが生む強気" (.confidenceUtilisationWeight) (optimism "設備が忙しくなった") boomMeaning
  , number
      2
      "返済の重さが冷ます強気"
      (.confidenceDebtWeight)
      ( \x ->
          "返済が重くなったとき、強気が冷める度合いは"
            <> times x
            <> if more x
              then "借金頼みの好況は、早めに終わりやすくなります。"
              else "返済が重くなっても、強気のまま借り続けがちです。"
      )
      "大きいほど、借金が重くなると早く弱気に転じる。"
  , number
      1
      "気分が変わるまでの年数"
      (.confidenceLag)
      ( \x ->
          versus "企業の気分が入れ替わるには" ((<> "年") . fixed 1) "ほどかかります" x
            <> if more x
              then "過熱も落ち込みも長引きます。"
              else "強気から弱気へ、変わるのが早い国です。"
      )
      "短いほど、強気と弱気が急に入れ替わる。"
  , number
      3
      "投機のための借入"
      (.speculation)
      ( \x ->
          "強気のときに増える投機の借金は"
            <> times x
            <> if more x
              then "好況が続くと企業の債務が積み上がり、後の利上げや不況が危険になります。"
              else "好況が続いても、企業の債務は膨らみにくい国です。"
      )
      "大きいほど、強気のときに借金が膨らむ。"
  , number
      1
      "倒産の連鎖しやすさ"
      (.defaultSensitivity)
      ( \x ->
          versus "利払いの負担がもうけの1割分重くなると、倒産は" ((<> "倍") . fixed 1 . exp . (0.1 *)) "に増えます" x
            <> if more x
              then "急な利上げや不況が、銀行危機に発展しやすい国です。"
              else "利上げや不況があっても、銀行が傷みにくい国です。"
      )
      "大きいほど、返済が重くなったとき倒産が一気に増え、銀行が傷む。"
  , number
      2
      "社会の脆さ"
      (.socialFragility)
      ( \x ->
          "同じ危機でも、社会の安定度が下がる速さは"
            <> times x
            <> if more x
              then "立て直しに使える時間が短くなります。"
              else "危機が起きても、立て直す時間があります。"
      )
      "大きいほど、同じ危機でも社会の安定度が速く下がる。"
  , share
      "就任前の政府の債務"
      (.initialPublicDebt)
      ( \x ->
          versus "金利が1ポイント上がると、国債の利子はいずれGDPの" (percent 1 . (0.01 *)) "分増えます" x
            <> if more x
              then "利上げのたびに、民間へ渡る利子が大きく増えます。"
              else "利上げしても、民間へ渡る利子はあまり増えません。"
      )
      "GDP比。多いほど、利上げで民間が受け取る利子も増える。"
  , share
      "就任前の企業の債務"
      (.initialFirmDebt)
      ( \x ->
          versus "貸出金利が1ポイント上がると、企業の利払いはGDPの" (percent 1 . (0.01 *)) "分増えます" x
            <> if more x
              then "利上げと不況に弱い国です。"
              else "利上げと不況に耐えやすい国です。"
      )
      "GDP比。多いほど、利上げと不況に弱い。"
  ]
    <> [ Trait
           { name
           , here = fixed 2 degree
           , nowadays = changed (fixed 2) (degreeOf' p) (degreeOf' present)
           , usual = fixed 2 (1 :: Double)
           , contrast =
               if degree > 0.95
                 then Nothing
                 else Just (heterodox name degree)
           , meaning = "1なら標準的な経済学の通り、0ならMMTの通り。" <> explanation
           }
       | (name, explanation, itemOf, _, always) <- doctrineItems
       , always || world.authority /= ConsolidatedGovernment
       , let degreeOf' q = itemOf q.doctrine
       , let degree = degreeOf' p
       ]
    <> [ x
       | p.openness > 0
       , x <-
           [ share
               "貿易の大きさ"
               (.openness)
               ( \x ->
                   versus "通貨が1割安くなると、インフレ率は直接には" (points . (log 1.1 *)) "上がります" x
                     <> if more x
                       then "為替レートと外国の景気に振り回されやすい国です。"
                       else "為替レートや外国の景気に、あまり左右されません。"
               )
               "平常時の輸出と輸入の、GDP比。大きいほど、為替レートと外国の景気に振り回される。"
           , share
               "平常の外貨準備"
               (.initialForeignReserves)
               ( \x ->
                   "通貨を買い支えるための外貨は"
                     <> times x
                     <> if more x
                       then "資金の流出に長く持ちこたえられます。"
                       else "資金が流出すると、早く底をつきます。"
               )
               "GDP比。この半分を割ると、投資家が不安になって通貨を売る。"
           , number
               1
               "通貨の売られやすさ"
               (.currencyFragility)
               ( \x ->
                   "信頼や外貨準備を失ったとき、通貨が売られる勢いは"
                     <> times x
                     <> if more x
                       then "物価高から通貨安へ、悪循環に入りやすい国です。"
                       else "信頼が揺らいでも、通貨は崩れにくい国です。"
               )
               "大きいほど、物価への信頼や外貨準備を失ったときに、通貨が大きく売られる。"
           ]
       ]
  where
    p = world.params
    present = shaped habits p
    changed :: (Double -> MisoString) -> Double -> Double -> Maybe MisoString
    changed display before after
      | display before == display after = Nothing
      | otherwise = Just (display after)
    typical = if p.openness > 0 then opened baseline else baseline
    number digits = trait (fixed digits)
    share = trait (percent 0)
    trait display name f story meaning =
      Trait
        { name
        , here = display (f p)
        , nowadays = changed display (f p) (f present)
        , usual = display (f typical)
        , contrast =
            if abs (f p - f typical) > 0.15 * f typical
              then Just (story (Pair (f p) (f typical)))
              else Nothing
        , meaning
        }
    -- Firms usually invest 7% of their capital per year.
    investing x = 0.01 * x / (realGrowth + depreciation)
    spending who x =
      versus
        ("貯蓄が100万円増えると、" <> who <> "の買い物は1年に")
        ((<> "万円") . fixed 1 . (100 *))
        "増えます"
        x
        <> if more x
          then "給付や利子で貯蓄が増えると、景気が過熱しやすくなります。"
          else "貯蓄が増えてもあまり使わないので、給付や利子が景気に響きにくくなります。"
    wealthMeaning = "資産が増えたとき、1年にどれだけ買い物に回すか。"
    optimism cause x =
      cause
        <> "とき、企業が強気になる度合いは"
        <> times x
        <> if more x
          then "好況が強気を呼び、強気が好況を呼んで、過熱しやすい国です。"
          else "好況でも企業は浮かれにくい国です。"
    boomMeaning = "大きいほど、好況が強気を呼び、強気が好況を呼ぶ。"

-- | A coefficient here, and in the standard world.
data Pair = Pair{own, standard :: !Double}

more :: Pair -> Bool
more x = x.own > x.standard

-- | "It is so much here (in the standard world, so much)."
versus
  :: MisoString -> (Double -> MisoString) -> MisoString -> Pair -> MisoString
versus before display after x =
  before
    <> display x.own
    <> after
    <> "(標準の世界では"
    <> display x.standard
    <> ")。"

times :: Pair -> MisoString
times x
  | ratio < 0.05 = "、ほとんどゼロです。"
  | ratio < 0.95 = "、標準の世界の" <> fixed 0 (max 1 (10 * ratio)) <> "割ほどです。"
  | otherwise = "、標準の世界の" <> fixed 1 ratio <> "倍です。"
  where
    ratio = x.own / x.standard

points :: Double -> MisoString
points x = fixed 1 (100 * x) <> "ポイント"

-- | The people of the standard world follow standard economics to the letter, so there is only
-- one direction.
heterodox :: MisoString -> Double -> MisoString
heterodox name degree = case name of
  "増税への備え" ->
    "家計が将来の増税とみなして節約するのは、増えた国債の"
      <> percent 0 degree
      <> "です(標準の世界では、すべて)。給付や減税が景気を押し上げる力は、その分だけ強くなります。"
      <> if degree < 0.3
        then "MMTの考え方に近く、家計は国債の量をほとんど気にしません。"
        else ""
  "国債への警戒" ->
    versus
      "国債がGDPの50%分増えると、長期金利が"
      (points . (0.02 *))
      "上がります"
      pair
      <> "国債を増やしても金利が上がりにくく、国債の信用も失いにくい国です。"
      <> if degree < 0.3
        then "MMTの考え方に近く、国債が増えただけでは、金利はほとんど上がりません。"
        else ""
  "政府の財政規律" ->
    "国債が平常より増えたとき、政府が増税する幅は"
      <> times pair
      <> "不況のときに増税が重なりにくい代わりに、国債は膨らみやすくなります。"
      <> if degree < 0.3
        then "MMTの考え方に近く、国債の量は増税の理由になりません。"
        else ""
  "企業の冷静さ" ->
    "強気や弱気が投資と投機を動かす力は"
      <> times (Pair (1 - 0.8 * degree) (1 - 0.8))
      <> "過熱もその反動も、大きくなりやすい国です。"
  _ ->
    "2〜3年先の見通しをもとに動く人は、"
      <> percent 0 degree
      <> "です(標準の世界では、全員)。残りの人は、最近の経験をもとに動きます。物価は落ち着くまでに時間がかかりますが、中央銀行が疑われても、予想は一気には崩れません。"
  where
    pair = Pair degree 1

politics :: Scenario -> [Trait]
politics world = case world.authority of
  ConsolidatedGovernment -> []
  IndependentGovernment mind -> temper mind
  PersuadableGovernment mind -> temper mind
  BargainingGovernment mind -> temper mind
  where
    temper mind =
      [ Trait
          { name = "就任時の政府の倹約ぶり"
          , here = fixed 2 mind.austerity
          , nowadays = Nothing
          , usual = fixed 2 moderate.austerity
          , contrast =
              if mind.austerity > moderate.austerity
                then
                  Just
                    ( "政府は"
                        <> date mind.austerityBegins
                        <> "から、赤字をGDPの"
                        <> percent 1 mind.targetDeficit
                        <> "に近づけようと支出を削ります。標準の世界の政府は、国債が増えたときに税率を上げますが、支出は削りません。不況でも削るので、その分を金融政策で支える必要があります。"
                    )
                else Nothing
          , meaning = "0なら、赤字を理由に支出を削らない。大きいほど、赤字を減らすために支出を速く削る。"
          }
      , Trait
          { name = "就任時の政府の気前のよさ"
          , here = fixed 1 mind.generosity
          , nowadays = Nothing
          , usual = fixed 1 moderate.generosity
          , contrast =
              if mind.generosity == moderate.generosity
                then Nothing
                else
                  Just
                    ( "給付や減税が決まる確率は"
                        <> times pair
                        <> if more pair
                          then "不況のときに、政府の助けを期待しやすい国です。"
                          else "不況になっても、政府の助けはあまり期待できません。"
                    )
          , meaning = "大きいほど、不況のときに給付や減税をしやすい。"
          }
      ]
      where
        pair = Pair mind.generosity moderate.generosity

scarcity :: Scenario -> [Trait]
scarcity world =
  [ Trait
      { name = "資源の不足"
      , here = date s.begins <> "から" <> duration (s.ends - s.begins)
      , usual = "なし"
      , nowadays = Nothing
      , contrast =
          Just
            ( "この間は、作れる量が"
                <> percent 0 s.capacityLoss
                <> "減り、費用も上がります。標準の世界には、決まって起きる資源不足はありません。"
            )
      , meaning = "終わりが近いなら待てるが、長引くと予想インフレ率に根づく。"
      }
  | s <- world.shocks
  ]
