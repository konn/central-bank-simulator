-- | Everything the game says, in Japanese.
module CentralBank.Web.View.Words
  ( -- * Numbers
    fixed
  , signed
  , percent

    -- * Time
  , date
  , duration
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
  , occasionTitle
  , occasionStory
  , headline
  , pastime
  , partyName
  , partyStory
  , offerStory
  , endingTitle
  , endingStory
  , alarmName
  , dialName
  , dialHelp
  , requestHelp
  , dialValue
  , dialStory
  , momentName
  , speedName
  , speedDetail
  , cadenceName
  , statisticName
  , fieldName
  , gradeName
  , evidenceOf
  , guideline
  , remark
  , advice
  , incidentStory
  , delay
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Word (Word64)
import Miso.String (MisoString, ms)
import Numeric (showFFloat)

import CentralBank.Assessment
import CentralBank.Assignments
import CentralBank.Countries
import CentralBank.Disturbance (IncidentKind (..))
import CentralBank.Economy
import CentralBank.Fiscal (Party (..), ReliefKind (..))
import CentralBank.Game
import CentralBank.Report
import CentralBank.Simulation (Blunder (..), Scenario (..))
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

-- | Which of the eight regular meetings of the year it is.
meetingNumber :: Double -> MisoString
meetingNumber t = "第" <> ms ((round (8 * t) - 1) `mod` 8 + 1 :: Int) <> "回"

ventureName :: Venture -> MisoString
ventureName = \case
  FreePlay -> "箱庭"
  Assigned -> "シナリオ"

ventureStory :: Venture -> MisoString
ventureStory = \case
  FreePlay -> "国と条件を自分で選んで、自由に試す。経済の裏側も、いつでものぞける。"
  Assigned -> "国の本当の性質は伏せられている。統計から見抜いて、任期を重ねる。種が変われば、国の中身も変わる。"

nationName :: Choice -> MisoString
nationName c = case c.venture of
  FreePlay -> countryName c.country
  Assigned -> assignmentName c.assignment

assignmentName :: Assignment -> MisoString
assignmentName = \case
  IndebtedState -> "国債大国"
  BoomingFirms -> "好況に沸く国"
  ScarceResources -> "資源危機の国"
  ThriftyState -> "倹約を掲げる国"
  UnknownLand -> "見知らぬ国"
  FailingBanks -> "銀行危機のさなか"
  RunawayInflation -> "物価高騰のさなか"
  DeepDepression -> "大不況のさなか"

assignmentStory :: Assignment -> MisoString
assignmentStory = \case
  IndebtedState -> "国債の残高がGDPを大きく上回る。その利子を誰が受け取っているのかは、分からない。"
  BoomingFirms -> "企業は強気で、借金をしながら投資を続けている。足元が固いのか、崩れやすいのかは分からない。"
  ScarceResources -> "まもなく資源が不足する。すぐに終わるのか、長引くのかは分からない。"
  ThriftyState -> "政府が、支出を切り詰めると公約した。どこまで本気なのかは分からない。"
  UnknownLand -> "何も知らされずに赴任する。すべてを統計から読み取るしかない。"
  FailingBanks -> "急な利上げで企業の倒産が相次ぎ、銀行が融資を止め始めた。残された時間は長くない。"
  RunawayInflation -> "金利ゼロを続けた末に、物価が年15%を超える勢いで上がっている。"
  DeepDepression -> "高い金利と政府の緊縮が重なり、5人に1人が職を失っている。"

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
  CentralBankWithInfluence -> "政府に要望できる"
  WholeGovernment -> "統合政府"

mandateStory :: Mandate -> MisoString
mandateStory = \case
  CentralBankOnly -> "金利と国債売買を決める。財政は政府が自分で決め、給付や減税がいつ行われるかは分からない。政権が代わることもある。"
  CentralBankWithInfluence ->
    "「中央銀行だけ」に加え、支出・税・公的資金について政府に要望を出せる。信頼が厚いほど聞き入れられるが、全部は通らない。"
  WholeGovernment -> "金利と国債売買に加え、支出・税・給付・公的資金・公的雇用もすべて自分で決める。"

occasionTitle :: Double -> Occasion -> MisoString
occasionTitle t = \case
  Inaugural -> "就任後、最初の会合"
  Regular -> "定例会合(" <> meetingNumber t <> ")"
  Extraordinary -> "臨時会合"
  Alarmed _ -> "緊急会合"
  Prompted kind -> incidentName kind
  Reformed party -> "政権交代: " <> partyName party <> "が与党に"

occasionStory :: Scenario -> Occasion -> MisoString
occasionStory scenario = \case
  Inaugural -> case scenario.blunder of
    Nothing ->
      "前任者は"
        <> ms scenario.priorYears
        <> "年間、金利も国債の保有も変えませんでした。右の「事務局の報告」とグラフで、引き継いだ経済を確かめてください。決定すると時間が動き始めます。"
    Just x ->
      "前任者は政策金利を"
        <> percent 1 x.rate
        <> "にしたまま、危機のさなかに更迭されました。社会の安定度はすでに警告の水準です。いまの設定は前任者のものなので、続ける必要はありません。決定すると時間が動き始めます。"
  Regular -> "次の会合までの政策を決めてください。"
  Extraordinary -> "時間を止めています。政策を決め直せます。"
  Alarmed Emergency -> "安定度が40%を割り、非常事態が宣言されました。このままでは体制がもちません。"
  Alarmed _ -> "社会の安定度が70%を割り、会合が招集されました。"
  Prompted kind -> incidentStory kind <> "様子を見るか、先に手を打つかを決めてください。"
  Reformed party -> partyStory party <> "新しい方針に合わせて、金融政策を見直すかを決めてください。"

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
  ReservesRanShort -> "銀行の資金繰りが悪化、中央銀行からの借り入れに頼る"
  ReservesRestored -> "銀行の資金繰りが落ち着く"
  AlarmRaised Emergency -> "政府、非常事態を宣言"
  AlarmRaised _ -> "各地で抗議のデモ、社会不安が広がる"
  Happened kind -> incidentName kind
  GovernmentFormed party -> "選挙で政権交代、" <> partyName party <> "の新政府が発足"

{- | What the newspapers print when nothing serious is going on, given the seed and the
number of the issue. No story returns before all others have been told.
-}
pastime :: Word64 -> Int -> MisoString
pastime seed issue = NonEmpty.toList pastimes !! fromInteger place
  where
    count = toInteger (length pastimes)
    -- The number of stories is prime, so that every stride visits all of them.
    stride = 1 + toInteger seed `mod` (count - 1)
    place = (toInteger seed `div` count + stride * toInteger issue) `mod` count

pastimes :: NonEmpty MisoString
pastimes =
  "カルガモの赤ちゃん、地球一周を達成"
    :| [ "大相撲火星場所、チョルノ富士が初優勝"
       , "迷子の気球、隣町の結婚式に乱入し祝福される"
       , "世界最長の流しそうめん、終点で行方不明に"
       , "図書館の猫、司書に昇進"
       , "冬眠し損ねたクマ、編み物教室に通い始める"
       , "国民的アイスの当たり棒、偽造団を摘発"
       , "深海魚の合唱団、来月に初の陸上公演"
       , "雪だるま、三度目の夏を越す"
       , "将棋ロボ、待ったを覚える"
       , "月面農園の大根、重力不足で空へ伸びる"
       , "伝書鳩、渋滞を理由に電車で通勤"
       , "全国あくび選手権、審判も眠り順位つかず"
       , "タヌキの化け学校、今年の卒業生は全員が郵便ポスト"
       , "百年眠っていた時計塔、三分だけ正しい時刻を示す"
       , "ペンギンの行進、横断歩道で四時間続く"
       , "新種のキノコ、発見者より先に記者会見"
       , "銭湯の富士山、描き直したら噴火していた"
       , "温泉につかるカピバラ、のぼせて表彰式を欠席"
       , "宇宙飛行士、忘れ物を取りに一度帰宅"
       , "かくれんぼ世界王者、優勝後も見つからず"
       , "パンダの写生大会、最優秀賞は白黒の抽象画"
       , "巨大プリン、揺れを観測し地震計が誤作動"
       , "方向音痴の渡り鳥、今年も北へ向かう"
       , "町内の綱引き、綱が先に切れて引き分け"
       , "こたつから出られない議員、中継で答弁"
       , "羊を数える大会、優勝者は決勝で熟睡"
       , "招き猫、左右の手を同時に挙げ体操と判明"
       , "砂漠で傘の専門店が開店、初日は店主も笑う"
       , "イルカの交通整理、港の船長らに好評"
       , "公園の池の主、実は長靴だった"
       ]

incidentName :: IncidentKind -> MisoString
incidentName = \case
  CostlyResources -> "資源の価格が急騰"
  CheapResources -> "資源の価格が急落"
  PoorHarvest -> "天候不順で農作物が不作"
  RichHarvest -> "農作物が記録的な豊作"
  MarketRally -> "株価が最高値を更新"
  MarketCrash -> "株価が暴落"
  Invention -> "画期的な新技術が登場"
  Scandal -> "大企業で不正会計が発覚"
  Festivity -> "国際的な祭典に国じゅうが沸く"
  Epidemic -> "感染症が流行"
  Disaster -> "大規模な災害が発生"
  BankRumour -> "「銀行が危ない」との噂、預金の引き出しに列"

incidentStory :: IncidentKind -> MisoString
incidentStory = \case
  CostlyResources -> "企業の費用が増え、しばらく物価を押し上げそうです。"
  CheapResources -> "企業の費用が減り、しばらく物価を押し下げそうです。"
  PoorHarvest -> "食料品が値上がりし、しばらく物価を押し上げそうです。"
  RichHarvest -> "食料品が値下がりし、しばらく物価を押し下げそうです。"
  MarketRally -> "消費と投資が勢いづき、雇用は増え、物価も上がりやすくなりそうです。"
  MarketCrash -> "消費と投資が冷え込み、失業が増えそうです。"
  Invention -> "企業の投資が増え、雇用も増えそうです。"
  Scandal -> "企業が投資に慎重になり、失業が増えそうです。"
  Festivity -> "消費が一時的に盛り上がり、雇用も増えそうです。"
  Epidemic -> "外出が減って消費が落ち込み、失業が増えそうです。"
  Disaster -> "生産設備が損なわれ、物価が上がりやすくなりそうです。復興のための投資は増える見込みです。"
  BankRumour -> "預金が現金に替えられ、銀行の準備預金が減っています。足りなくなると貸し出しが滞ります。緊急融資で支えられます。"

partyName :: Party -> MisoString
partyName = \case
  Centrists -> "中道派"
  Austerians -> "緊縮派"
  Builders -> "積極財政派"
  TaxCutters -> "減税派"
  Levellers -> "再分配派"

-- | What a party does in power, and what that usually leads to.
partyStory :: Party -> MisoString
partyStory = \case
  Centrists -> "税率と支出を平常の水準に戻し、投資の補助や課税もやめます。"
  Austerians ->
    "税率を上げ、財政赤字を減らすために支出を少しずつ削ります。年を追うごとに失業が増えそうです。"
  Builders ->
    "政府支出を増やし、企業の投資にも補助を出します。失業は減り、物価は上がりやすくなりそうです。"
  TaxCutters ->
    "税率を下げ、企業の投資に手厚い補助を出します。景気はすぐに熱を帯び、物価が上がりやすくなりそうです。"
  Levellers ->
    "所得税を上げて投資にも課税し、支出と給付に回します。はじめは失業が増えますが、支出が増えるにつれて和らぎそうです。"

offerStory :: Mandate -> MisoString
offerStory = \case
  WholeGovernment -> "国民の多くが、あなたの続投を望んでいます。"
  _ -> "政府から、もう1期続けてほしいと打診がありました。"

endingTitle :: Ending -> MisoString
endingTitle = \case
  Defeated why -> downfallTitle why
  Dismissed -> "総裁、再任されず"
  Retired -> "総裁、惜しまれて退任"

endingStory :: Mandate -> Ending -> MisoString
endingStory mandate = \case
  Defeated why -> downfallStory why
  Dismissed -> case mandate of
    WholeGovernment -> "任期満了にあたり、国民は別の指導者を選んだ。十分な信頼を得られなかったとみられる。"
    _ -> "政府は任期満了にあたり、後任の総裁を指名した。十分な信頼を得られなかったとみられる。"
  Retired -> "続投の求めを辞退し、任期満了で職を退いた。経済は次の総裁に引き継がれる。"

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
  EmergencyLoans -> fixed 0 x <> "%"
  ReserveInterest -> fixed 0 x <> "%"
  CapitalRule -> fixed 1 x <> "%"
  Spending -> fixed 1 x <> "%"
  Tax -> fixed 1 x <> "%"
  WorkerPayments -> fixed 2 x <> "%"
  OwnerPayments -> fixed 2 x <> "%"
  PublicJobs -> fixed 0 x <> "%"
  BankSupport -> fixed 1 x <> "倍"

speedName :: Speed -> MisoString
speedName = \case
  Slow -> "ゆっくり"
  Brisk -> "ふつう"
  Fast -> "速い"

momentName :: Moment -> MisoString
momentName = \case
  Passing -> "▶ 時間が進んでいます"
  Meeting -> "● 決定を待っています"
  Shaken -> "● 出来事: 決定を待っています"
  Alerted -> "● 緊急: 決定を待っています"
  Asked -> "● 続投するかを決めてください"
  Honoured -> "■ 退任しました"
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
dialStory :: Dial -> MisoString
dialStory = \case
  PolicyRate ->
    "お金を借りる費用が増え、企業の投資や家計の買い物が減る。仕事が減って失業が増え、時間をかけて物価の上昇も鈍る。その間、国債の利払いは増える。"
  BondHoldings -> "中央銀行が国債を買うと、長期の金利が少し下がり、景気をわずかに支える。政策金利に比べると、効果はずっと小さい。"
  EmergencyLoans ->
    "預金が一斉に引き出されて準備預金が足りなくなった銀行に、中央銀行が貸す。貸し渋りを防げるが、自己資本の不足は直せない。平時から開けておくと、銀行が大胆になって好況期の借金が膨らむ。"
  ReserveInterest ->
    "銀行が中央銀行に預けているお金への利子を減らすと、国債の利払いの負担は軽くなる。その分だけ銀行の配当が減り、資産家の消費が少し冷える。"
  CapitalRule ->
    "銀行は利益をためて備えを厚くし、貸出金利も上がる。危機に強くなるが、景気は冷える。基準を高くするほど、好況期の過剰な借金も抑えられる。"
  Spending -> "政府が買う分だけ仕事が増え、失業が減る。人手が足りなくなると、物価が上がる。"
  Tax -> "家計の手取りが減って買い物が減る。失業が増え、時間をかけて物価の上昇も鈍る。"
  WorkerPayments -> "受け取った人がよく使うので、消費が増えて失業が減る。やがて物価も上がる。"
  OwnerPayments -> "貯蓄に回る分が多いので、同じ額でも労働者への給付より効果が小さい。"
  PublicJobs ->
    "仕事のない人を、政府がふつうの6割の賃金で雇う。失業はすぐに減り、費用は失業給付が減る分だけ軽くなる。景気が良くなれば自然に縮む。"
  BankSupport -> "銀行の自己資本が足りないときだけ、不足を埋める。貸し渋りや破綻を防ぐ手段で、平時には何も起きない。"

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
  FirmDebt -> "企業の債務"
  CapitalAdequacy -> "銀行の自己資本比率"
  BondShare -> "中央銀行の国債保有"
  PublicStake -> "銀行に残る公的資金"
  ReserveCover -> "銀行の準備預金"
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
    | m.evidence > 0 -> "貸し渋りの期間は全体の" <> percent 0 m.evidence
    | otherwise -> "貸し渋りなし"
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
  _ -> ""

advice :: Advice -> MisoString
advice = \case
  Tighten -> "教科書どおりなら、利上げを考える場面です。"
  TightenGently -> "教科書どおりなら利上げを考える場面ですが、借金の多い企業や銀行が耐えられるかに注意が必要です。"
  Ease -> "教科書どおりなら、利下げを考える場面です。"
  EaseWithBonds -> "景気を支えたい場面ですが、利下げの余地がほとんどありません。国債の買い増しという手があります。"
  Wait -> "教科書どおりなら、いま大きく動かす必要はなさそうです。"
  Torn -> "物価高と失業が重なっています。利上げは失業を、利下げは物価高を悪化させかねず、どちらを優先するかはあなた次第です。"
