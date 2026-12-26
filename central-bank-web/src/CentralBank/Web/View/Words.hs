-- | Everything the game says, in Japanese.
module CentralBank.Web.View.Words
  ( -- * Numbers
    fixed
  , signed
  , percent

    -- * Time
  , date
  , meetingNumber

    -- * The game
  , countryName
  , countryStory
  , mandateName
  , mandateStory
  , occasionTitle
  , occasionStory
  , headline
  , downfallTitle
  , downfallStory
  , alarmName
  , dialName
  , dialHelp
  , dialValue
  , speedName
  )
where

import Miso.String (MisoString, ms)
import Numeric (showFFloat)

import CentralBank.Countries
import CentralBank.Economy
import CentralBank.Fiscal (ReliefKind (..))
import CentralBank.Game
import CentralBank.Report
import CentralBank.Web.Dial
import CentralBank.Web.Model (Speed (..))

-- | With the given number of decimals, and never "-0.0".
fixed :: Int -> Double -> MisoString
fixed digits x = ms (showFFloat (Just digits) (rounded + 0) "")
  where
    scale = 10 ^ digits
    rounded = fromIntegral (round (x * scale) :: Integer) / scale

signed :: Int -> Double -> MisoString
signed digits x
  | x > 0 && fixed digits x /= fixed digits 0 = "+" <> fixed digits x
  | otherwise = fixed digits x

-- | From a fraction.
percent :: Int -> Double -> MisoString
percent digits x = fixed digits (100 * x) <> "%"

date :: Double -> MisoString
date t = ms (months `div` 12 + 1) <> "年目 " <> ms (months `mod` 12 + 1) <> "月"
  where
    months = floor (12 * t + 1e-6) :: Int

-- | Which of the eight regular meetings of the year it is.
meetingNumber :: Double -> MisoString
meetingNumber t = "第" <> ms ((round (8 * t) - 1) `mod` 8 + 1 :: Int) <> "回"

countryName :: Country -> MisoString
countryName = \case
  Ordinary -> "ふつうの国"
  ConcentratedWealth -> "金利生活者の国"
  SharedWealth -> "貯蓄する労働者の国"
  Overborrowed -> "借りすぎた企業の国"
  Undersupplied -> "資源の乏しい国"
  Austere -> "緊縮派の国"

countryStory :: Country -> MisoString
countryStory = \case
  Ordinary -> "大きな歪みのない経済。操作に慣れるのに向く。"
  ConcentratedWealth -> "国債が多く、その利子は一部の資産家が受け取る。"
  SharedWealth -> "国債が多く、その利子は広く労働者が受け取る。"
  Overborrowed -> "好況に乗った企業が、借金を膨らませている。"
  Undersupplied -> "2年目から3年目にかけて、資源が不足する見込み。"
  Austere -> "2年目から、政府が財政赤字をゼロにしようとする。"

mandateName :: Mandate -> MisoString
mandateName = \case
  CentralBankOnly -> "中央銀行だけ"
  WholeGovernment -> "統合政府"

mandateStory :: Mandate -> MisoString
mandateStory = \case
  CentralBankOnly -> "金利と国債売買を決める。財政は政府が自分で決め、給付や減税がいつ行われるかは分からない。"
  WholeGovernment -> "金利と国債売買に加え、支出・税・給付・公的資金もすべて自分で決める。"

occasionTitle :: Double -> Occasion -> MisoString
occasionTitle t = \case
  Inaugural -> "就任後、最初の会合"
  Regular -> "定例会合(" <> meetingNumber t <> ")"
  Extraordinary -> "臨時会合"
  Alarmed _ -> "緊急会合"

occasionStory :: Occasion -> MisoString
occasionStory = \case
  Inaugural -> "経済はいま落ち着いています。政策を決めると、時間が動き始めます。"
  Regular -> "次の会合までの政策を決めてください。"
  Extraordinary -> "時間を止めています。政策を決め直せます。"
  Alarmed Emergency -> "非常事態が宣言されました。このままでは体制がもちません。"
  Alarmed _ -> "社会不安が広がり、会合が招集されました。"

headline :: Event -> MisoString
headline = \case
  ReliefEnacted CashPayment size ->
    "政府、家計への現金給付を決定(GDP比で年" <> percent 1 size <> ")"
  ReliefEnacted TaxCut size ->
    "政府、減税を決定(税率を" <> fixed 1 (100 * size) <> "ポイント引き下げ)"
  ReliefExpired CashPayment -> "現金給付が終了"
  ReliefExpired TaxCut -> "減税が期限切れ、税率は元の水準へ"
  ShortageBegan -> "資源不足が深刻に、工場の操業に制約"
  ShortageEnded -> "資源の供給が正常に戻る"
  BailoutBegan -> "政府、銀行に公的資金を注入"
  BailoutRepaid -> "銀行、公的資金を返し終える"
  BanksFailed -> "大手銀行が破綻処理に、預金者も損失を負担"
  AlarmRaised Emergency -> "政府、非常事態を宣言"
  AlarmRaised _ -> "各地で抗議のデモ、社会不安が広がる"

downfallTitle :: Collapse -> MisoString
downfallTitle = \case
  Overthrown Coup -> "軍が政権を掌握"
  Overthrown Assassination -> "中央銀行総裁、暗殺される"
  Overthrown Revolution -> "政府が倒れる、総裁は国外へ"
  BrokenDown _ -> "経済が破綻、国際機関の管理下へ"

downfallStory :: Collapse -> MisoString
downfallStory = \case
  Overthrown Coup -> "預金の引き出しが止まり、行政は麻痺した。総裁は拘束されたと伝えられる。"
  Overthrown Assassination -> "通貨は信用を失い、暴動が続いていた。後任は決まっていない。"
  Overthrown Revolution -> "職を失った人々が蜂起した。総裁は亡命したとみられる。"
  BrokenDown RunawayPrices -> "物価の動きに歯止めがかからなくなり、通貨は役目を果たさなくなった。"
  BrokenDown BondMarketVanished -> "国債がほとんど姿を消し、銀行も家計も安全な資産を失った。"
  BrokenDown Ungovernable -> "もはや誰にも、経済の状態を測ることができない。"

alarmName :: Alarm -> MisoString
alarmName = \case
  Quiet -> "平穏"
  Warning -> "警告"
  Emergency -> "非常事態"

dialName :: Dial -> MisoString
dialName = \case
  PolicyRate -> "政策金利"
  BondHoldings -> "国債の保有目標"
  Spending -> "政府支出"
  Tax -> "税率"
  WorkerPayments -> "労働者への給付"
  OwnerPayments -> "資産家への給付"
  BankSupport -> "銀行への公的資金"

dialHelp :: Dial -> MisoString
dialHelp = \case
  PolicyRate -> "銀行間の短期金利"
  BondHoldings -> "発行済みの国債のうち、中央銀行が持つ割合"
  Spending -> "平時のGDPに対する割合"
  Tax -> "所得に対する割合"
  WorkerPayments -> "GDP比、年あたり"
  OwnerPayments -> "GDP比、年あたり"
  BankSupport -> "資本不足を埋める速さ。0なら救済しない。増額は承認に2会合かかる"

dialValue :: Dial -> Double -> MisoString
dialValue dial x = case dial of
  PolicyRate -> fixed 2 x <> "%"
  BondHoldings -> fixed 0 x <> "%"
  Spending -> fixed 1 x <> "%"
  Tax -> fixed 1 x <> "%"
  WorkerPayments -> fixed 2 x <> "%"
  OwnerPayments -> fixed 2 x <> "%"
  BankSupport -> fixed 1 x <> "倍"

speedName :: Speed -> MisoString
speedName = \case
  Slow -> "1年 = 1分"
  Brisk -> "1年 = 15秒"
  Fast -> "1年 = 4秒"
