-- | Technical terms, each with an explanation that appears on hover, focus or tap.
module CentralBank.Web.View.Glossary
  ( Term (..)
  , term
  , termName
  )
where

import Miso (View, text)
import Miso.Html.Element qualified as H
import Miso.Html.Property qualified as HP
import Miso.String (MisoString)

import CentralBank.Web.Dial
import CentralBank.Web.Statistic
import CentralBank.Web.View.Words

data Term
  = Figure !Statistic
  | Instrument !Dial
  | LendingMood
  | CabinetApproval
  deriving (Show, Eq)

termName :: Term -> MisoString
termName = \case
  Figure statistic -> statisticName statistic
  Instrument dial -> dialName dial
  LendingMood -> "銀行の貸出姿勢"
  CabinetApproval -> "内閣支持率"

-- | The name of a term, with its explanation on demand.
term :: Term -> View context props model message
term x =
  H.span_
    [HP.class_ "term", HP.tabindex_ "0"]
    [ text (termName x)
    , H.span_ [HP.class_ "tip", HP.role_ "tooltip"] [text (meaning x)]
    ]

meaning :: Term -> MisoString
meaning = \case
  CabinetApproval ->
    "世論調査で、いまの政府を支持する人の割合。暮らし向きがよいと高く、平時は60%ほど。政権が代わると期待で上がり、1年ほどで実情に見合う水準へ近づく。"
  LendingMood -> "銀行がどれだけ貸し出しに応じているか。自己資本が足りなくなると貸し渋り、企業は投資できなくなる。"
  Instrument dial -> case dial of
    PolicyRate ->
      "中央銀行が決める、ごく短期の金利。ほかの金利の土台になる。現実の中央銀行は、一度に0.25〜0.75ポイントずつ動かすことが多い。0%より低くするのがマイナス金利で、銀行が中央銀行にお金を預けると、利子を取られる。"
    BondHoldings ->
      "政府が発行した国債のうち、中央銀行が持とうとする割合。目標を変えると、1年ほどかけて実際の保有が近づく。増やすことを量的緩和という。"
    ForeignExchange ->
      "中央銀行が外貨を売り買いして、自国の通貨の値段を動かすこと。買えば外貨準備が増え、売れば減る。"
    EmergencyLoans ->
      "中央銀行が、資金繰りに困った銀行の「最後の貸し手」になること。0%でも決済に必要な分は貸すが、高い罰則金利をとるので、銀行は貸し出しを控える。100%なら、ほぼふつうの金利で貸す。"
    ReserveInterest ->
      "銀行が中央銀行に預けている準備預金に付ける利子。政策金利の何%にするかで表す。政策金利がマイナスなら、銀行から取る割合になる。"
    CapitalRule ->
      "銀行が目指すべき自己資本比率。10%が平常。高いほど損失に強く、バブルも膨らみにくくなるが、貸し出しの費用が増える。急に上げると、銀行が貸し出しを絞る。"
    Spending -> "政府が公共事業や行政サービスなどに使う額。平時のGDP(国内で1年間に生み出される価値の合計)に対する割合で表す。"
    Tax -> "家計の所得のうち、税として納める割合。"
    WorkerPayments -> "働く人々への現金給付。受け取った分の多くが買い物に使われる。"
    OwnerPayments -> "株式や国債などの資産を多く持つ層への現金給付。貯蓄に回る分が多い。"
    PublicJobs -> "仕事が見つからない人に、公的な仕事を保証する制度。この世界では、転職中などの2%を除いた失業者が対象になる。"
    BankSupport -> "自己資本が足りなくなった銀行に、政府が資金を入れる速さ。0なら助けない。"
  Figure statistic -> case statistic of
    Inflation -> "物価が1年あたり何%の速さで上がっているか。高すぎると暮らしが苦しくなり、マイナスだと景気が冷えやすい。目標は2%。"
    Unemployment -> "働きたい人のうち、仕事が見つからない人の割合。この世界では5%くらいが平常。"
    OutputGap ->
      "国の生産が、平常時の水準からどれだけ離れているか。プラスなら好況、マイナスなら不況。GDPは、国内で1年間に生み出される価値の合計。"
    LongRate -> "期間の長い国債の金利。これから先の政策金利の見通しで決まり、中央銀行が国債を多く持つと少し下がる。"
    LoanRate -> "企業が銀行から借りるときの金利。政策金利と長期金利につれて動く。"
    Deficit -> "政府の支出が収入を上回る額。GDPに対する割合。同じ額だけ、民間の手元のお金が増える。"
    PublicInterest -> "政府と中央銀行が、国債などの利子として民間に払う額。GDPに対する割合。受け取る人にとっては収入になる。"
    PublicDebt -> "政府が発行した国債の残高。GDPに対する割合。"
    DebtCredit ->
      "投資家がどれだけ安心して国債を買っているか。国債が増えすぎたり、赤字や利払いが膨らんだりすると下がり、長期金利が上がって通貨も売られる。0%になると誰も国債を買わなくなり、政府は支払いに行き詰まる。国債が増えても誰も気にしない国では、100%のまま動かない。"
    FirmDebt -> "企業が銀行から借りているお金。GDPに対する割合。多いほど、利上げや不況で返済に行き詰まりやすい。"
    CapitalAdequacy -> "貸し倒れが出たときに損失を吸収できる、銀行自身のお金の割合。7%を割ると貸し渋りが始まる。"
    BondShare -> "発行済みの国債のうち、中央銀行が実際に持っている割合。"
    PublicStake -> "政府が銀行に入れた公的資金のうち、まだ返されていない額。GDPに対する割合。"
    ReserveCover ->
      "銀行がすぐに支払いに使えるお金。預金に対する割合。中央銀行が国債を多く持つほど増え、預金が現金で引き出されると減る。5%ほどを割ると足りなくなる。"
    ExchangeRate ->
      "外国のお金の値段。平常を100とし、120なら、同じ外貨を買うのに2割多く払う。大きいほど自国の通貨が安い。"
    CurrentAccount ->
      "貿易や利子の受け払いで、外国から受け取った額から支払った額を引いたもの。GDPに対する割合。マイナスなら、その分だけ外国から借りている。"
    ForeignReserves ->
      "中央銀行が持っている外貨。GDPに対する割合。通貨を買い支えるときの元手で、平常の半分を割ると投資家が不安になり、通貨が売られやすくなる。"
    SharePrices ->
      "株式の値段の指数。経済の成長に見合う分を除き、記録が始まったときを100とする。企業の利益が増え、金利が下がるほど高くなる。強気が行き過ぎると、利益に見合わない値段がつく。"
    LandPrices ->
      "土地の値段の指数。経済の成長に見合う分を除き、記録が始まったときを100とする。株価より遅れて動き、金利の影響を強く受ける。3か月遅れで公表される。"
    WorkerIncome -> "家計の手取り所得のうち、労働者が受け取っている割合。"
    WorkerWealth -> "家計の資産のうち、労働者が持っている割合。"
    Trust -> "人々が総裁の仕事ぶりをどう見ているか。物価50点、雇用30点、金融20点の合計で、100点が満点。どれも数年かけてゆっくり動く。"
    TrustInPrices -> "インフレ率が目標の2%に近いほど上がる。高すぎても低すぎても下がる。50点満点。"
    TrustInJobs -> "失業率が平常の5%以下なら上がり、それより悪いほど下がる。30点満点。"
    TrustInFinance -> "銀行がふつうに貸し出しているときは上がり、貸し渋りや破綻で下がる。20点満点。"
    Stability ->
      "社会がどれだけ落ち着いているか。100%が最良で、70%を割ると警告、40%を割ると非常事態、0%で体制が崩壊する。深刻な危機の間だけ下がり、総裁への信頼が低いほど速い。危機が去ると数年かけて戻る。"
    UnrestOverBanks -> "銀行の貸し渋りや破綻で失われた安定。"
    UnrestOverPrices -> "物価が1年に10%を超えて動くと、安定が失われ始める。"
    UnrestOverJobs -> "失業率が15%を超えると、安定が失われ始める。"
