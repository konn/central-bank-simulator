{- | Everything the game says, in Japanese. The names, news and stories come from
"CentralBank.Web.Texts"; the labels of the controls and figures are here.
-}
module CentralBank.Web.View.Words
  ( -- * Numbers
    fixed
  , signed
  , percent

    -- * Time
  , date
  , duration
  , monthsUntil
  , timeLeft
  , meetingNumber

    -- * The game
  , ventureName
  , ventureStory
  , nationName
  , assignmentName
  , assignmentStory
  , countryName
  , countryStory
  , mandateName
  , mandateStory
  , occasionWords
  , headline
  , fadName
  , pastime
  , partyName
  , claimName
  , claimStory
  , counselStory
  , habitStory
  , partyStory
  , offerStory
  , endingTitle
  , endingStory
  , finalHeadline
  , alarmName
  , dialName
  , dialHelp
  , requestHelp
  , dialValue
  , changeWords
  , dialStory
  , dialCaution
  , momentName
  , speedName
  , themeName
  , speedDetail
  , cadenceName
  , statisticName
  , tabName
  , doctrineItems
  , fieldName
  , gradeName
  , evidenceOf
  , guideline
  , remark
  , strainStory
  , swingStory
  , advice
  , debtStory
  , delay
  )
where

import Data.Bits (shiftR)
import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import Miso.String (MisoString, ms)
import Miso.String qualified as MS
import Numeric (showFFloat)

import CentralBank.Assessment
import CentralBank.Assignments
import CentralBank.Bubble (Craze (..), Fad (..))
import CentralBank.Council (Band (..), Claim (..), Demand (..), Turn (..))
import CentralBank.Countries
import CentralBank.Disturbance (IncidentKind (..))
import CentralBank.Economy
import CentralBank.Economy.Dynamics (Habit (..))
import CentralBank.Economy.Params (Doctrine (..))
import CentralBank.Fiscal (Party, ReliefKind (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Replay (Change (..))
import CentralBank.Report
import CentralBank.Simulation (Action, Blunder (..), Scenario (..))
import CentralBank.Wages (Stage (..))
import CentralBank.Web.Briefing
import CentralBank.Web.Dial
import CentralBank.Web.Model
  ( Cadence (..)
  , Choice (..)
  , Moment (..)
  , Speed (..)
  , Venture (..)
  )
import CentralBank.Web.Statistic
import CentralBank.Web.Tab
import CentralBank.Web.Texts (Card (..), Texts (..), fill, plain)
import CentralBank.Web.Texts qualified as Texts
import CentralBank.Web.Theme (Theme (..))

-- | With the given number of decimals, and never "-0.0".
fixed :: Int -> Double -> MisoString
fixed digits x = ms (showFFloat (Just digits) (rounded + 0) "")
  where
    scale = 10 ^ digits
    rounded = fromIntegral (round (x * scale) :: Integer) / scale

signed :: Int -> Double -> MisoString
signed digits x
  | fixed digits x == fixed digits 0 = "±0"
  | x > 0 = "+" <> fixed digits x
  | otherwise = "−" <> fixed digits (-x)

-- | From a fraction.
percent :: Int -> Double -> MisoString
percent digits x = fixed digits (100 * x) <> "%"

date :: Double -> MisoString
date t
  | months < 0 = "就任の" <> ms (-months) <> "か月前"
  | otherwise =
      ms (months `div` 12 + 1) <> "年目 " <> ms (months `mod` 12 + 1) <> "月"
  where
    months = floor (12 * t + 1e-6) :: Int

-- | From years.
duration :: Double -> MisoString
duration t
  | months < 12 = ms months <> "か月"
  | months `mod` 12 == 0 = ms (months `div` 12) <> "年"
  | otherwise = ms (months `div` 12) <> "年" <> ms (months `mod` 12) <> "か月"
  where
    months = ceiling (12 * t - 1e-6) :: Int

{- | How many months there are from one tick to a later one, as the dates on the screen count
them: a deadline later in the same month is no month away.
-}
monthsUntil :: Int -> Int -> Int
monthsUntil now later = max 0 (month later - month now)
  where
    month tick = (12 * tick) `div` stepsPerYear

-- | How much time is left, given the present and the deadline in ticks.
timeLeft :: Int -> Int -> MisoString
timeLeft now deadline = case monthsUntil now deadline of
  0 -> "今月が期限"
  n -> "期限まであと" <> ms n <> "か月"

-- | Which of the eight regular meetings of the year it is.
meetingNumber :: Double -> MisoString
meetingNumber t = "第" <> ms ((round (8 * t) - 1) `mod` 8 + 1 :: Int) <> "回"

ventureName :: Texts -> Venture -> MisoString
ventureName texts = nameOf . texts.ventures

ventureStory :: Texts -> Venture -> MisoString
ventureStory texts = storyOf . texts.ventures

nationName :: Texts -> Choice -> MisoString
nationName texts c = case c.venture of
  FreePlay -> countryName texts c.country
  Assigned -> assignmentName texts c.assignment

assignmentName :: Texts -> Assignment -> MisoString
assignmentName texts = nameOf . texts.assignments

assignmentStory :: Texts -> Assignment -> MisoString
assignmentStory texts = storyOf . texts.assignments

countryName :: Texts -> Country -> MisoString
countryName texts = nameOf . texts.countries

countryStory :: Texts -> Country -> MisoString
countryStory texts = storyOf . texts.countries

mandateName :: Texts -> Mandate -> MisoString
mandateName texts = nameOf . texts.mandates

mandateStory :: Texts -> Mandate -> MisoString
mandateStory texts = storyOf . texts.mandates

-- | What the player is told in a meeting: a title and a text.
occasionWords
  :: Texts
  -> Scenario
  -> Seed
  -> Double
  -> Maybe Party
  -- ^ Who governs.
  -> Occasion
  -> (MisoString, MisoString)
occasionWords texts scenario seed t governing = \case
  Inaugural -> case scenario.blunder of
    Nothing -> scene Texts.TakingOffice [("years", ms scenario.priorYears)]
    Just x -> scene Texts.TakingOverCrisis [("rate", percent 1 x.rate)]
  Regular -> scene Texts.RegularMeeting [("number", meetingNumber t)]
  Extraordinary -> scene Texts.ExtraordinaryMeeting []
  Alarmed Emergency -> scene Texts.EmergencyMeeting []
  Alarmed _ -> scene Texts.WarningMeeting []
  Mistrusted Emergency -> scene Texts.DebtEmergencyMeeting []
  Mistrusted _ -> scene Texts.DebtWarningMeeting []
  Prompted kind -> scene Texts.IncidentMeeting (about (texts.incidents kind))
  Gripped fad Settled ->
    excited fad Settled (texts.scenes Texts.SoftLandingMeeting)
  Gripped fad craze ->
    let (name, story) =
          excited fad craze $
            texts.incidents (if craze == Burst then BubbleBurst else Mania)
     in scene Texts.IncidentMeeting [("name", name), ("story", story)]
  Pressed Raging -> scene Texts.WagePeakMeeting []
  Pressed _ -> scene Texts.WageMeeting []
  Consulted _ ->
    scene
      Texts.CouncilMeeting
      [("party", maybe "" (partyName texts) governing)]
  Reformed party -> scene Texts.ReformMeeting (about (texts.parties party))
  where
    scene what values =
      let words' = texts.scenes what
       in ( fill values (NonEmpty.head words'.name)
          , fill values (NonEmpty.head words'.story)
          )
    -- Every bubble is told in words of its own.
    excited fad craze x =
      let choose = fill (fadWords texts seed fad craze) . pick
          pick xs = variant xs seed fad craze
       in (choose x.name, choose x.story)
    about x = [("name", nameOf x), ("story", storyOf x)]

headline :: Texts -> Seed -> Event -> MisoString
headline texts seed = \case
  ReliefEnacted CashPayment size ->
    says Texts.PaymentDecided [("size", percent 1 size)]
  ReliefEnacted TaxCut size ->
    says Texts.TaxCutDecided [("size", fixed 1 (100 * size))]
  ReliefExpired CashPayment -> says Texts.PaymentEnded []
  ReliefExpired TaxCut -> says Texts.TaxCutEnded []
  ShortageBegan -> says Texts.ShortageBegan []
  ShortageEnded -> says Texts.ShortageEnded []
  BailoutBegan -> says Texts.BailoutBegan []
  BailoutRepaid -> says Texts.BailoutRepaid []
  BanksFailed -> says Texts.BanksFailed []
  ReservesRanShort -> says Texts.ReservesRanShort []
  ReservesRestored -> says Texts.ReservesRestored []
  ForeignReservesRanLow -> says Texts.ForeignReservesRanLow []
  AlarmRaised Emergency -> says Texts.EmergencyDeclared []
  AlarmRaised _ -> says Texts.UnrestSpread []
  DebtDoubted Emergency -> says Texts.DebtShunned []
  DebtDoubted _ -> says Texts.DebtDoubted []
  Happened kind -> nameOf (texts.incidents kind)
  Raving fad craze -> raveHeadline texts seed fad craze
  Rallied stage -> case stage of
    Stirring -> says Texts.WagesStirred []
    Spreading -> says Texts.WagesSpread []
    Raging -> says Texts.WagesRaged []
    Settling -> says Texts.WagesSettled []
  GovernmentFormed party ->
    says Texts.GovernmentFormed [("party", partyName texts party)]
  Changed habit stronger -> case (habit, stronger) of
    (Boldness, True) -> says Texts.FirmsGrewBold []
    (Boldness, False) -> says Texts.FirmsGrewWary []
    (Alertness, True) -> says Texts.PricesWatched []
    (Alertness, False) -> says Texts.PricesForgotten []
    (Flightiness, True) -> says Texts.MoneyGrewFlighty []
    (Flightiness, False) -> says Texts.MoneySettledDown []
    (Brittleness, True) -> says Texts.PatienceRanThin []
    (Brittleness, False) -> says Texts.PatienceReturned []
  Negotiated what -> case what of
    Demanded claim -> says Texts.DemandMade (about claim)
    Complied claim -> says Texts.DemandMet (about claim)
    Defied claim -> says Texts.DemandDefied (about claim)
    PromiseBroken -> says Texts.PromiseBroken []
    Obeyed -> says Texts.GovernmentObeyed []
  where
    says what values = fill values (texts.headlines what)
    about claim = [("demand", claimName texts claim)]

-- | What the fad is about. None returns before all others have had their time.
fancyOf :: Texts -> Seed -> Fad -> Texts.Fancy
fancyOf texts (Seed seed) (Fad n) = rotate texts.fads seed n

fadName :: Texts -> Seed -> Fad -> MisoString
fadName texts seed fad = (fancyOf texts seed fad).name

-- | The words for the blanks of texts about a fad.
fadWords :: Texts -> Seed -> Fad -> Craze -> [(MisoString, MisoString)]
fadWords texts seed fad craze =
  [ ("name", x.name)
  , ("alias", oneOf x.aliases)
  , ("goods", oneOf x.goods)
  ]
  where
    x = fancyOf texts seed fad
    oneOf =
      maybe x.name (\names -> variant names seed fad craze) . NonEmpty.nonEmpty

raveHeadline :: Texts -> Seed -> Fad -> Craze -> MisoString
raveHeadline texts seed fad craze =
  fill (fadWords texts seed fad craze) (chosen craze)
  where
    -- A long bubble gets new words every time, as long as there are any.
    chosen = \case
      Overheated n -> last (foldl' another [] (map Overheated [1 .. n]))
      other -> variant (candidatesFor other) seed fad other
    another used now =
      used
        <> [ variant
               ( fromMaybe
                   (candidatesFor now)
                   ( NonEmpty.nonEmpty
                       (NonEmpty.filter (`notElem` used) (candidatesFor now))
                   )
               )
               seed
               fad
               now
           ]
    -- Its own headlines come up as often as all others together.
    candidatesFor now = case (fancyOf texts seed fad).own now of
      [] -> texts.crazes now
      mine ->
        let common = texts.crazes now
         in NonEmpty.appendList common (take (length common) (cycle mine))

-- | Always the same one for the same moment of the same fad.
variant :: NonEmpty a -> Seed -> Fad -> Craze -> a
variant xs (Seed seed) (Fad n) craze = rotate xs scrambled (5 * n + rank)
  where
    -- So that it does not go together with the choice of the fad.
    scrambled = (seed * 0x9e3779b97f4a7c15) `shiftR` 32
    rank = case craze of
      Trending -> 0
      Began -> 1
      Overheated k -> 1 + k
      Burst -> 4
      Settled -> 3

{- | What the newspapers print when nothing serious is going on, given the seed and the
number of the issue. No story returns before all others have been told.
-}
pastime :: NonEmpty MisoString -> Word64 -> Int -> MisoString
pastime = rotate

-- | Take one after the other, in an order that depends on the seed.
rotate :: NonEmpty a -> Word64 -> Int -> a
rotate stories seed issue = NonEmpty.toList stories !! fromInteger place
  where
    count = toInteger (length stories)
    -- A stride that has no divisor in common with the number of stories visits all.
    stride =
      until (\n -> gcd n count == 1) (+ 1) (1 + toInteger seed `mod` count)
    place = (toInteger seed `div` count + stride * toInteger issue) `mod` count

partyName :: Texts -> Party -> MisoString
partyName texts = nameOf . texts.parties

-- | What a party does in power, and what that usually leads to.
partyStory :: Texts -> Party -> MisoString
partyStory texts = storyOf . texts.parties

claimName :: Texts -> Claim -> MisoString
claimName texts = nameOf . texts.demands

-- | What the government says when it makes a demand.
claimStory :: Texts -> Demand -> MisoString
claimStory texts d =
  fill
    [("now", shownAs d.before), ("level", shownAs d.level)]
    (NonEmpty.head (texts.demands d.claim).story)
  where
    shownAs = dialValue (dialOf d.claim) . (100 *)

-- | What the staff says about meeting a demand on the policy rate or the bonds.
counselStory :: Claim -> Counsel -> MisoString
counselStory claim c = case claim of
  LowerRate -> ofRate "下げすぎ"
  HigherRate -> ofRate "上げすぎ"
  MoreBonds -> ofBonds "増やす" "緩和" "上げて"
  FewerBonds -> ofBonds "減らす" "引き締め" "下げて"
  _ -> ""
  where
    ofRate beyond = case c.suspicion of
      Harmless -> "応じても、金利は" <> compared "です。" "めです。" <> unharmed
      Divisive -> "応じても、金利は" <> compared "です。" "めです。" <> divided
      Doubtful ->
        "応じると、金利は" <> compared "で" "くなり" <> "、少し" <> beyond <> "です。" <> blame
      Servile ->
        "応じると、金利は" <> compared "で" "くなり" <> "、" <> beyond <> "です。" <> blame
    ofBonds trade direction remedy =
      "国債を"
        <> trade
        <> "のは、金融の"
        <> direction
        <> "に当たります。金利は"
        <> case c.suspicion of
          Harmless -> compared "です。" "めです。" <> "応じても、" <> unharmed
          Divisive -> compared "です。" "めです。" <> divided
          Doubtful -> already "気味"
          Servile -> already "すぎ"
      where
        already degree =
          "すでに"
            <> compared "で" "く"
            <> "、"
            <> direction
            <> degree
            <> "です。応じると、"
            <> blame
            <> ( if c.curable
                   then "金利を目安の近くまで" <> remedy <> "おけば、評判は傷つきません。"
                   else ""
               )
    unharmed = "独立性の評判は傷つきません。"
    divided =
      "ただ、政府寄りの動きなので、「迎合」とみるか「柔軟」とみるか、世論が割れそうです。この後に"
        <> (if claim `elem` [LowerRate, MoreBonds] then "物価高" else "失業")
        <> "がひどくなると、独立性の評判が下がります。"
    blame = case c.suspicion of
      Servile -> "政府の言いなりと見られ、独立性の評判が大きく下がります。"
      _ -> "独立性の評判が少し下がります。"
    single = c.guide.lower >= c.guide.upper
    below = c.resulting < c.guide.lower
    end = if below then c.guide.lower else c.guide.upper
    gap
      | below || c.resulting > c.guide.upper = 100 * (c.resulting - end)
      | otherwise = 0
    -- The guide itself is in the report of the staff, but only as far as it can be set.
    standard
      | attainable end == end = "教科書の目安"
      | otherwise =
          "教科書の計算("
            <> percent 1 end
            <> (if single then "" else if below then "以上" else "以下")
            <> ")"
    compared ifEqual ifApart
      | abs gap <= 0.25 && single = standard <> "とほぼ同じ" <> ifEqual
      | abs gap <= 0.25 = "教科書の目安の範囲内" <> ifEqual
      | otherwise =
          standard
            <> "より"
            <> fixed 1 (abs gap)
            <> "ポイント"
            <> (if gap > 0 then "高" else "低")
            <> ifApart

-- | What the staff makes of a habit that has become stronger, or weaker.
habitStory :: Habit -> Bool -> MisoString
habitStory habit stronger = case (habit, stronger) of
  (Boldness, True) -> "平穏が続いて、企業が危険に慣れてきたようです。次の好況では、前より強気に借金を増やすかもしれません。"
  (Boldness, False) ->
    "痛い目を見た企業が、慎重になっているようです。しばらくは過熱しにくい代わりに、金融を緩めても勢いがつきにくいかもしれません。"
  (Alertness, True) ->
    "物価の見通しを気にする人が増えたようです。信頼があれば物価は早く落ち着きますが、疑われると予想が崩れやすくなります。"
  (Alertness, False) ->
    "物価の見通しを気にする人が減ったようです。予想は動きにくくなりますが、約束だけで予想を導くのも難しくなります。"
  (Flightiness, True) -> "投資家が、この国の通貨を手放しやすくなったようです。外貨準備を厚めに保つと安心です。"
  (Flightiness, False) -> "投資家が、この国の通貨を落ち着いて持つようになったようです。"
  (Brittleness, True) -> "国民の我慢が、限界に近づいているようです。次に危機が起きると、社会の安定度は前より速く下がりそうです。"
  (Brittleness, False) -> "安定した暮らしが続き、社会に粘り強さが出てきたようです。"

offerStory :: Texts -> Mandate -> MisoString
offerStory texts =
  plain . texts.offers . \case
    WholeGovernment -> Texts.ByPeople
    _ -> Texts.ByGovernment

endingTitle :: Texts -> Mandate -> Ending -> MisoString
endingTitle texts mandate = nameOf . texts.endings . finish mandate

endingStory :: Texts -> Mandate -> Ending -> MisoString
endingStory texts mandate = storyOf . texts.endings . finish mandate

-- | What the newspapers write about the ending.
finalHeadline :: Texts -> Mandate -> Ending -> MisoString
finalHeadline texts mandate = plain . texts.finales . finish mandate

finish :: Mandate -> Ending -> Texts.Finish
finish mandate = \case
  Dismissed -> case mandate of
    WholeGovernment -> Texts.DismissedByPeople
    _ -> Texts.DismissedByGovernment
  Retired -> Texts.Retired
  Resigned -> Texts.Resigned
  Defeated why -> case why of
    Overthrown Coup -> Texts.Coup
    Overthrown Assassination -> Texts.Assassination
    Overthrown Revolution -> Texts.Revolution
    BrokenDown RunawayPrices -> Texts.RunawayPrices
    BrokenDown BondMarketVanished -> Texts.BondMarketVanished
    BrokenDown DebtRepudiated -> Texts.DebtRepudiated
    BrokenDown Ungovernable -> Texts.Ungovernable

-- | For cards that have only one wording.
nameOf, storyOf :: Card -> MisoString
nameOf x = plain (NonEmpty.head x.name)
storyOf x = plain (NonEmpty.head x.story)

alarmName :: Alarm -> MisoString
alarmName = \case
  Quiet -> "平穏"
  Warning -> "警告"
  Emergency -> "非常事態"

dialName :: Dial -> MisoString
dialName = \case
  PolicyRate -> "政策金利"
  BondHoldings -> "国債の保有目標"
  ForeignExchange -> "為替介入"
  EmergencyLoans -> "銀行への緊急融資"
  ReserveInterest -> "準備預金への付利"
  CapitalRule -> "銀行の自己資本の基準"
  Spending -> "政府支出"
  Tax -> "税率"
  WorkerPayments -> "労働者への給付"
  OwnerPayments -> "資産家への給付"
  PublicJobs -> "公的雇用の保証"
  BankSupport -> "銀行への公的資金"

dialHelp :: Dial -> MisoString
dialHelp = \case
  PolicyRate -> "銀行間の短期金利"
  BondHoldings -> "発行済みの国債のうち、中央銀行が持つ割合"
  ForeignExchange -> "外貨を売買する額(GDP比、年あたり)。右に動かすと外貨を買って通貨安に、左なら売って通貨高に"
  EmergencyLoans -> "資金繰りに困った銀行に、進んで貸す度合い"
  ReserveInterest -> "政策金利に対する割合"
  CapitalRule -> "貸出に対して、銀行に備えさせる自己資本"
  Spending -> "平時のGDPに対する割合"
  Tax -> "所得に対する割合"
  WorkerPayments -> "GDP比、年あたり"
  OwnerPayments -> "GDP比、年あたり"
  PublicJobs -> "失業者のうち、公的な仕事を保証する割合"
  BankSupport -> "資本不足を埋める速さ。0なら救済しない。増額は承認に2会合かかる"

-- | What a request to the government is about.
requestHelp :: Dial -> MisoString
requestHelp = \case
  BankSupport -> "資本不足を埋める速さ。平常は1.0倍、0なら救済しない"
  dial -> dialHelp dial

dialValue :: Dial -> Double -> MisoString
dialValue dial x = case dial of
  PolicyRate -> fixed 2 x <> "%"
  BondHoldings -> fixed 0 x <> "%"
  ForeignExchange
    | x > 0 -> fixed 2 x <> "%を買う"
    | x < 0 -> fixed 2 (-x) <> "%を売る"
    | otherwise -> "しない"
  EmergencyLoans -> fixed 0 x <> "%"
  ReserveInterest -> fixed 0 x <> "%"
  CapitalRule -> fixed 1 x <> "%"
  Spending -> fixed 1 x <> "%"
  Tax -> fixed 1 x <> "%"
  WorkerPayments -> fixed 2 x <> "%"
  OwnerPayments -> fixed 2 x <> "%"
  PublicJobs -> fixed 0 x <> "%"
  BankSupport -> fixed 1 x <> "倍"

themeName :: Theme -> MisoString
themeName = \case
  Automatic -> "自動"
  Light -> "ライト"
  Dark -> "ダーク"

speedName :: Speed -> MisoString
speedName = \case
  Slow -> "ゆっくり"
  Brisk -> "ふつう"
  Fast -> "速い"

momentName :: Moment -> MisoString
momentName = \case
  Passing -> "▶ 時間が進んでいます"
  Meeting -> "● 決定を待っています"
  Summoned -> "● 臨時会合: 決定を待っています"
  Shaken -> "● 出来事: 決定を待っています"
  Alerted -> "● 緊急: 決定を待っています"
  Asked -> "● 続投するかを決めてください"
  Honoured -> "■ 職を離れました"
  Lost -> "■ 終了"

speedDetail :: Speed -> MisoString
speedDetail = \case
  Slow -> "1年 = 1分"
  Brisk -> "1年 = 15秒"
  Fast -> "1年 = 4秒"

cadenceName :: Cadence -> MisoString
cadenceName = \case
  EveryMeeting -> "毎回"
  HalfYearly -> "半年ごと"
  Yearly -> "1年ごと"
  OnlyAlarms -> "緊急時だけ"

-- | How long something takes, from years.
delay :: Double -> MisoString
delay years
  | years <= 0 = "すぐに"
  | years < 1 = ms (round (12 * years) :: Int) <> "か月後"
  | otherwise = fixed 0 years <> "年後"

-- | Why an instrument works the way it generally does.

{- | What was decided about one setting. Settings from other versions of the game keep the
name that they have in the archive.
-}
changeWords :: Change -> MisoString
changeWords x = case lookup x.setting dials of
  Just dial -> dialName dial <> " " <> maybe "" (inUnits dial) x.level
  Nothing -> case lookup x.setting requests of
    Just dial ->
      dialName dial
        <> maybe "の要望を取り下げ" (("の要望 " <>) . inUnits dial) x.level
    Nothing
      | x.setting == "investmentSupport" ->
          "企業の投資への補助 " <> maybe "" ((<> "%") . fixed 1 . (100 *)) x.level
      | x.setting == "pledging" -> "政府の要求に応じると約束"
      | otherwise -> ms x.setting <> " " <> maybe "" (fixed 2) x.level
  where
    inUnits dial level =
      dialValue dial (if dial == BankSupport then level else 100 * level)
    dials =
      [ ("policyRate", PolicyRate)
      , ("bondShareTarget", BondHoldings)
      , ("intervention", ForeignExchange)
      , ("emergencyLending", EmergencyLoans)
      , ("reserveRemuneration", ReserveInterest)
      , ("capitalRequirement", CapitalRule)
      , ("spendingShare", Spending)
      , ("taxRate", Tax)
      , ("workerRelief", WorkerPayments)
      , ("ownerRelief", OwnerPayments)
      , ("jobGuarantee", PublicJobs)
      , ("bankSupport", BankSupport)
      ]
    requests =
      [ ("askedSpending", Spending)
      , ("askedTaxes", Tax)
      , ("askedBankSupport", BankSupport)
      ]

dialStory :: Dial -> MisoString
dialStory = \case
  PolicyRate ->
    "お金を借りる費用が増え、企業の投資や家計の買い物が減る。仕事が減って失業が増え、時間をかけて物価の上昇も鈍る。その間、国債の利払いは増える。0%より下げることもできるが、預金の利子は0%より下がらないので銀行の利ざやが消え、長く続けると貸し渋りを招く。"
  BondHoldings -> "中央銀行が国債を買うと、長期の金利が少し下がり、景気をわずかに支える。政策金利に比べると、効果はずっと小さい。"
  ForeignExchange ->
    "中央銀行が外貨を買うと、自国の通貨が安くなる。輸出が増えて輸入が減り、雇用が増えるが、輸入品の値上がりで物価も上がる。外貨を売れば逆に通貨を支えられるが、売れるのは手持ちの外貨準備がある間だけ。"
  EmergencyLoans ->
    "預金が一斉に引き出されて準備預金が足りなくなった銀行に、中央銀行が貸す。貸し渋りを防げるが、自己資本の不足は直せない。平時から開けておくと、銀行が大胆になって好況期の借金が膨らむ。"
  ReserveInterest ->
    "銀行が中央銀行に預けているお金への利子を減らすと、国債の利払いの負担は軽くなる。その分だけ銀行の配当が減り、資産家の消費が少し冷える。ただし、人々が将来の増税に備える国では、国債の増え方が緩むことで、かえって景気が上向く。マイナス金利の間は逆に銀行が払う側になるので、0%に下げると銀行の負担が軽くなる。"
  CapitalRule ->
    "銀行は利益をためて備えを厚くし、貸出金利も上がる。危機に強くなるが、景気は冷える。基準を高くするほど、好況期の過剰な借金も抑えられる。"
  Spending -> "政府が買う分だけ仕事が増え、失業が減る。人手が足りなくなると、物価が上がる。"
  Tax ->
    "家計の手取りが減って買い物が減る。失業が増え、時間をかけて物価の上昇も鈍る。ただし、人々が将来の増税に備える国では、もう備えていた分だけ影響が小さい。"
  WorkerPayments -> "受け取った人がよく使うので、消費が増えて失業が減る。やがて物価も上がる。"
  OwnerPayments ->
    "貯蓄に回る分が多いので、同じ額でも労働者への給付より効果が小さい。人々が将来の増税に備える国では、その備えのほうが大きくなり、かえって失業が増える。"
  PublicJobs ->
    "仕事のない人を、政府がふつうの6割の賃金で雇う。失業はすぐに減り、費用は失業給付が減る分だけ軽くなる。景気が良くなれば自然に縮む。"
  BankSupport -> "銀行の自己資本が足りないときだけ、不足を埋める。貸し渋りや破綻を防ぐ手段で、平時には何も起きない。"

-- | What to know about a dial at the drafted policy rate, when rates are not positive.
dialCaution :: Action -> Dial -> Maybe MisoString
dialCaution draft dial = case dial of
  PolicyRate
    | rate < 0 ->
        Just
          "マイナス金利は銀行の利ざやを削ります。長く続けると貸し渋りを招きます。「準備預金への付利」を0%に下げると、銀行の負担が軽くなります。"
  ReserveInterest
    | rate < 0 -> Just "政策金利がマイナスの間は、銀行が払う側です。0%に下げると、銀行の負担が軽くなります。"
    | rate == 0 -> Just "政策金利が0%の間は、動かしても何も起きません。"
  _ -> Nothing
  where
    rate = reading PolicyRate draft

statisticName :: Statistic -> MisoString
statisticName = \case
  Inflation -> "インフレ率"
  Unemployment -> "失業率"
  OutputGap -> "GDPギャップ"
  LongRate -> "長期金利"
  LoanRate -> "貸出金利"
  Deficit -> "財政赤字"
  PublicInterest -> "国債の利払い"
  PublicDebt -> "政府の債務"
  DebtCredit -> "国債の信用"
  FirmDebt -> "企業の債務"
  CapitalAdequacy -> "銀行の自己資本比率"
  BondShare -> "中央銀行の国債保有"
  PublicStake -> "銀行に残る公的資金"
  ExchangeRate -> "為替レート"
  CurrentAccount -> "経常収支"
  ForeignReserves -> "外貨準備"
  ReserveCover -> "銀行の準備預金"
  SharePrices -> "株価"
  LandPrices -> "地価"
  WorkerIncome -> "労働者の所得の割合"
  WorkerWealth -> "労働者の資産の割合"
  Trust -> "総裁への信頼"
  TrustInPrices -> "物価"
  TrustInJobs -> "雇用"
  TrustInFinance -> "金融"
  Stability -> "社会の安定度"
  UnrestOverBanks -> "銀行の危機"
  UnrestOverPrices -> "物価の混乱"
  UnrestOverJobs -> "失業"

{- | The items of a doctrine, with what each means and how to set it. The last one is
whether it matters to a player who is the government.
-}
doctrineItems
  :: [ ( MisoString
       , MisoString
       , Doctrine -> Double
       , Double -> Doctrine -> Doctrine
       , Bool
       )
     ]
doctrineItems =
  [ ( "増税への備え"
    , "家計が、政府の赤字と増えた国債をいずれ来る増税とみなし、その分だけ買い物を控える。大きいほど、給付や利子が景気を押し上げない。"
    , (.taxForesight)
    , \taxForesight d -> d{taxForesight}
    , True
    )
  , ( "国債への警戒"
    , "国債が平常より増えると、投資家が高い金利を求める。長期金利と貸出金利が上がり、企業の投資が減る。"
    , (.riskPremium)
    , \riskPremium d -> d{riskPremium}
    , True
    )
  , ( "政府の財政規律"
    , "国債が平常より増えると、政府が増税して元の水準に戻そうとする。"
    , (.budgetRule)
    , \budgetRule d -> d{budgetRule}
    , False
    )
  , ( "企業の冷静さ"
    , "大きいほど、強気や弱気が投資を振り回さず、投機のための借金も膨らみにくい。"
    , (.composure)
    , \composure d -> d{composure}
    , True
    )
  , ( "先を読む人"
    , "経験ではなく、2〜3年先の見通しをもとに動く人の割合。見通しを出すのは、最近の実績、中央銀行の約束、国債の量をそれぞれ重んじる3人の予測者で、よく当てた人に耳を傾ける人が増える。大きいほど、物価や金利を放っておいたときに予想が一気に動く。"
    , (.foresight)
    , \foresight d -> d{foresight}
    , True
    )
  ]

tabName :: Tab -> MisoString
tabName = \case
  Activity -> "景気"
  Money -> "お金と銀行"
  Assets -> "株と土地"
  Abroad -> "外国"
  People -> "人々"
  Details -> "細かい数字"
  Everything -> "すべて"

fieldName :: Field -> MisoString
fieldName = \case
  Prices -> "物価の安定"
  Jobs -> "雇用"
  Finance -> "金融の安定"
  Fairness -> "分配"

gradeName :: Grade -> MisoString
gradeName = \case
  Excellent -> "優"
  Good -> "良"
  Passable -> "可"
  Poor -> "不可"

evidenceOf :: Mark -> MisoString
evidenceOf m = case m.field of
  Prices -> "目標との差は平均" <> points <> "ポイント"
  Jobs -> "平常を超えた失業は平均" <> points <> "ポイント"
  Finance
    | m.evidence > 0 -> "貸し渋りか国債不安が、期間の" <> percent 0 m.evidence
    | otherwise -> "貸し渋りも国債不安もなし"
  Fairness -> "労働者の取り分は" <> signed 1 (100 * m.evidence) <> "ポイント"
  where
    points = fixed 1 (100 * m.evidence)

-- | What to compare a statistic of the briefing with.
guideline :: Statistic -> MisoString
guideline = \case
  Inflation -> "目標 2%"
  Unemployment -> "平常 5%前後"
  CapitalAdequacy -> "平常 10%前後"
  FirmDebt -> "110%を超えたら注意"
  ExchangeRate -> "平常 100。大きいほど通貨安"
  ForeignReserves -> "平常 GDPの15%前後"
  _ -> ""

remark :: Finding -> MisoString
remark f = case (f.statistic, f.verdict, f.side) of
  (Inflation, Normal, _) -> "目標に近い水準です。"
  (Inflation, Notable, Above) -> "目標を上回っています。"
  (Inflation, Alarming, Above) -> "目標を大きく上回り、暮らしを圧迫しています。"
  (Inflation, Notable, Below) -> "目標を下回っています。"
  (Inflation, Alarming, Below) -> "物価が下がり始めています。"
  (Unemployment, Normal, _) -> "平常の範囲です。"
  (Unemployment, Notable, Above) -> "仕事を探す人が増えています。"
  (Unemployment, Alarming, Above) -> "深刻な失業です。長引けば社会の安定を損ないます。"
  (Unemployment, _, Below) -> "人手不足で、賃金と物価が上がりやすい状態です。"
  (CapitalAdequacy, Notable, _) -> "損失への備えが薄くなっています。"
  (CapitalAdequacy, Alarming, _) -> "備えが足りず、貸し渋りが起きています。"
  (CapitalAdequacy, Normal, _) -> "損失への備えは十分です。"
  (FirmDebt, Notable, _) -> "借金が多めで、利上げの影響を受けやすい状態です。"
  (FirmDebt, Alarming, _) -> "借金が重く、急な利上げは連鎖倒産を招きかねません。"
  (FirmDebt, Normal, _) -> "無理のない水準です。"
  (ExchangeRate, Normal, _) -> "平常に近い水準です。"
  (ExchangeRate, Notable, Above) -> "通貨安です。輸出は伸びますが、輸入品が値上がりします。"
  (ExchangeRate, Alarming, Above) -> "通貨が大きく売られ、輸入品の値上がりが物価を押し上げています。"
  (ExchangeRate, _, Below) -> "通貨高です。物価は抑えられますが、輸出企業が苦しくなります。"
  (ForeignReserves, Normal, _) -> "通貨を支える余力があります。"
  (ForeignReserves, Notable, _) -> "残りが少なく、投資家が不安を感じ始める水準です。"
  (ForeignReserves, Alarming, _) -> "ほぼ尽きています。買い戻すまで、通貨は売られやすくなります。"
  _ -> ""

-- | A shortage of reserves, told apart from a shortage of capital. The first argument is
-- how readily the central bank lends in an emergency, from 0 to 1.
strainStory :: Double -> Report -> Strain -> MisoString
strainStory lending x strain =
  ( if soundCapital
      then "銀行の自己資本は十分ですが、支払いに使うお金(準備預金)が足りません。"
      else "銀行は自己資本が減っているうえに、支払いに使うお金(準備預金)も足りません。"
  )
    <> case strain of
      Slight ->
        "不足はわずかで、貸し出しへの影響もまだ小さいので、様子を見てもかまいません。不足が広がるようなら、緊急融資で支えます。"
      Supported ->
        "緊急融資で支えている最中なので、そのせいで貸し出しが滞る心配はほとんどありません。不足が解消したら閉じます。"
      Severe ->
        "そのせいで貸し出しが約"
          <> percent 0 (heldBack lending x)
          <> "絞られています。「銀行に対する手段」の緊急融資を"
          <> (if lending > 0 then "さらに広げる" else "考える")
          <> "場面です。"
    <> (if soundCapital then "" else "緊急融資では、自己資本の不足は直せません。")
  where
    soundCapital = soundBanks x

{- | Why the prices of shares or land deserve attention. It must not tell whether there is
a bubble, only what the published figures suggest (docs/DESIGN.md §6.18).
-}
swingStory :: Report -> Side -> NonEmpty Finding -> MisoString
swingStory x side found = case side of
  Above ->
    MS.intercalate "、" (zipWith dear ("最初の水準の" : repeat "") figures)
      <> "に上がっています。"
      <> ( if SharePrices `elem` figures
             then
               "企業の利益や金利だけでは説明しにくい高さで、急に下がると景気が冷え、失業が増えやすくなります。"
             else "地価は好景気や低い金利だけでも上がるので、行き過ぎとは限りません。"
         )
      <> ( if heavyDebts x
             then "企業の債務も多いので、下がったときに貸し渋りまで重ならないか、注意が必要です。"
             else
               "企業の債務は落ち着いているので、下がっても貸し渋りにまで広がるおそれは小さそうです。"
         )
  Below ->
    MS.intercalate "、" (zipWith cheap ("最初の水準より" : repeat "") figures)
      <> "低くなっています。"
      <> "たいていは、景気や利益の悪化か、高い金利を映したものです。値段そのものより、元の原因に手を打つ場面です。"
  where
    figures = map (.statistic) (NonEmpty.toList found)
    dear compared statistic =
      statisticName statistic
        <> "が"
        <> compared
        <> fixed 1 (measure statistic x / 100)
        <> "倍"
    cheap compared statistic =
      statisticName statistic
        <> "が"
        <> compared
        <> fixed 0 (100 - measure statistic x)
        <> "%"

-- | What the doubt about public debt means, and what helps.
debtStory :: Mandate -> Report -> MisoString
debtStory mandate x =
  ( case x.debtAlarm of
      Quiet -> "▲ 国債を警戒する投資家が出始めました。"
      Warning -> "▲ 国債を敬遠する投資家が増え、長期金利が上がっています。"
      Emergency -> "■ 国債の買い手が消えかけています。残された時間は長くありません。"
  )
    <> "国債の信用は"
    <> percent 0 x.debtCredit
    <> "で、0%になると政府は支払いに行き詰まります。必要なのは、赤字と利払いを減らすことです。"
    <> case mandate of
      WholeGovernment -> "増税や支出の削減と、利下げが効きます。"
      CentralBankWithInfluence -> "政府には財政の立て直しを求め、自分では利下げで利払いを軽くできます。"
      CentralBankOnly -> "財政は政府が決めるので、あなたにできるのは、利下げで利払いを軽くすることです。"
    <> "国債の保有目標を上げれば時間を稼げますが、物価高を招きやすくなります。"

advice :: Mandate -> Advice -> MisoString
advice mandate = \case
  Tighten -> "利上げを考える場面です。"
  TightenGently -> "利上げを考える場面ですが、借金の多い企業や銀行が耐えられるかに注意が必要です。"
  Ease -> "利下げを考える場面です。"
  EaseOtherwise [] -> "景気を支えたい場面ですが、使える手はほとんど残っていません。これまでの緩和が効いてくるのを待つことになります。"
  EaseOtherwise means ->
    "景気を支えたい場面ですが、ふつうの利下げの余地はほとんどありません。残っている手は、"
      <> mconcat (intersperse "、" (map remedy means))
      <> "です。"
  Wait -> "いま大きく動かす必要はなさそうです。"
  Enough -> "金利はもう目安に届いているので、効いてくるのを待つ場面です。"
  Overdone -> "金利はもう目安を通り越しています。このまま効いてくるのを待つか、目安の近くへ戻すかを考える場面です。"
  Apart -> "目安からは離れていますが、物価と失業を合わせて見ると過熱も不況も目立たないので、急いで動かす必要はなさそうです。"
  Outside -> "物価高と失業が重なっています。何を優先するにしても、いまの金利は目安の外にあります。"
  Torn -> "物価高と失業が重なっています。利上げは失業を、利下げは物価高を悪化させかねず、どちらを優先するかはあなた次第です。"
  where
    remedy = \case
      ForeignExchange -> "外貨を買うこと"
      Spending
        | mandate == WholeGovernment -> "政府支出を増やすこと"
        | otherwise -> "政府に支出を増やすよう求めること"
      PolicyRate -> "短い間のマイナス金利"
      CapitalRule -> "銀行の自己資本の基準を下げること"
      BondHoldings -> "国債を買い増すこと(効果は小さい)"
      dial -> dialName dial
