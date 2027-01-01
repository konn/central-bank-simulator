{- | Games that are kept in the browser (docs/DESIGN.md §8.8): their JSON, and how a
game is brought back from it.

There are two parts per game. The list of all games needs only the 'Summary'. The
'Details' are the decisions, the published statistics, and the state of the country, with
which 'reopen' goes on even if the model has changed since (docs/DESIGN.md §8.9).

The names in the JSON are in the players' browsers. New things may be added if the reader
has a default for them. Whatever cannot be read is dropped without a word.
-}
module CentralBank.Web.Archive
  ( Entry (..)
  , Summary (..)
  , Details (..)
  , summarise
  , detailsOf
  , reopen
  , strengthened
  , recordOf

    -- * JSON
  , encodeSummary
  , encodeDetails
  , decodeSummary
  , decodeDetails
  , decodeShelf

    -- * Carrying games to other browsers
  , Parcel (..)
  , unpack
  , encodeBrief
  , Delivery (..)
  , Receipt (..)
  , receiptFor
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Either (partitionEithers)
import Data.List (find, transpose)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Miso.JSON
import Miso.String (MisoString, fromMisoString, ms)
import Miso.String qualified as MS

import CentralBank.Assessment (Mark (..), assess)
import CentralBank.Economy (Collapse (..), Regime (Unshakeable), stepsPerYear)
import CentralBank.Economy.Params (Doctrine (..), leaning)
import CentralBank.Game
  ( Ending (..)
  , Game
  , Phase (..)
  , elapsed
  , history
  , latestReport
  , phase
  , snapshots
  )
import CentralBank.Keep qualified as Keep
import CentralBank.Replay
import CentralBank.Report (Alarm (..), Report (..))
import CentralBank.Revival
import CentralBank.Web.Briefing (Record (..), recordSince, since)
import CentralBank.Web.Choice

data Entry = Entry
  { key :: !MisoString
  , updated :: !MisoString
    -- ^ The date and the time, in words.
  , summary :: !Summary
  }
  deriving (Show, Eq)

data Summary = Summary
  { title :: !MisoString
    -- ^ The name that the player gave to the game, or nothing.
  , conditions :: !Choice
  , years :: !Double
    -- ^ In office.
  , confidence :: !Double
    -- ^ The trust in the governor.
  , ending :: !(Maybe Ending)
  }
  deriving (Show, Eq)

data Details = Details
  { course :: !Course
  , reports :: !(NonEmpty Report)
    -- ^ Newest first. Not all of them, and rounded.
  , averages :: !(Maybe Averages)
  , marks :: ![Mark]
  , state :: !(Maybe Keep.Value)
    -- ^ What the future of the country depends on. 'Nothing' if the game is over, or from
    -- before the state was kept.
  }
  deriving (Show, Eq)

-- | What cannot be told exactly from some of the reports.
data Averages = Averages{meanInflation, meanUnemployment, tension :: !Double}
  deriving (Show, Eq)

summarise :: MisoString -> Choice -> Game -> Summary
summarise title conditions g =
  Summary
    { title
    , conditions
    , years = fromIntegral (elapsed g) / fromIntegral stepsPerYear
    , confidence = rounded (latestReport g).trust
    , ending = case phase g of
        Over why -> Just why
        _ -> Nothing
    }

detailsOf :: Choice -> Game -> Details
detailsOf choice g =
  Details
    { course = courseOf g
    , reports = excerpt (history g)
    , averages =
        Just
          Averages
            { meanInflation = rounded record.averageInflation
            , meanUnemployment = rounded record.averageUnemployment
            , tension = rounded record.tenseYears
            }
    , marks =
        [ m{evidence = rounded m.evidence} | m <- assess (since 0 (history g))
        ]
    , state = stateOf choice g
    }
  where
    record = recordSince 0 (history g)

-- | The whole time in office.
recordOf :: Details -> Record
recordOf d = case d.averages of
  Nothing -> rough
  Just x ->
    rough
      { averageInflation = x.meanInflation
      , averageUnemployment = x.meanUnemployment
      , tenseYears = x.tension
      }
  where
    rough = recordSince 0 d.reports

-- | Only the countries of the scenarios are drawn from the seed.
stateOf :: Choice -> Game -> Maybe Keep.Value
stateOf choice = preserve (choice.venture == Assigned)

{- | Bring a game back: from its state if possible, and else from the decisions, if they
still lead to the same statistics. Otherwise the statistics tell what the country must be
like. 'Nothing' if all of this is impossible: if the game is over and the model has changed
since, or if the game is from a later version.
-}
reopen :: Choice -> Details -> Maybe (Revival, Game)
reopen choice d =
  (d.state >>= revive setup facts . Just)
    <|> ((Retraced,) <$> retraced choice d)
    <|> if maybe True legible d.state
      then revive setup facts Nothing
      else Nothing
  where
    setup = setupOf choice
    facts =
      Facts
        { course = d.course
        , published = d.reports
          -- It takes a while to find out, and only spoiler mode needs it.
        , past = maybe [] (NonEmpty.tail . snapshots) (retraced choice d)
        }

-- | The same game, worked out from its decisions alone.
retraced :: Choice -> Details -> Maybe Game
retraced choice d = do
  g <- retrace (setupOf choice) d.course
  guard (alike (excerpt (history g)) d.reports)
  pure g

{- | Adds the state to a game that was kept without it, as long as its decisions still
reproduce it exactly. A later version could only estimate it.
-}
strengthened :: Choice -> Details -> Maybe Details
strengthened choice d = do
  guard (not (isJust d.state) && d.course.stand `notElem` [Ended, Abandoned])
  g <- retraced choice d
  x <- stateOf choice g
  pure d{state = Just x}

-- | Up to the rounding in the archive.
alike :: NonEmpty Report -> NonEmpty Report -> Bool
alike xs ys =
  length xs == length ys
    && and (NonEmpty.zipWith (\x y -> all (agree x y) columns) xs ys)
  where
    -- A figure that one of them lacks is newer than the kept game.
    agree x y c = fromMaybe True (close <$> c.get x <*> c.get y)
    -- Not an equation, so that numbers which are not finite never agree.
    close a b = abs (a - b) <= 1e-4 * abs a + 1e-6

{- | One report per month, or fewer after many years. The newest is always there, and so is
the one from the first day in office.
-}
excerpt :: NonEmpty Report -> NonEmpty Report
excerpt (latest :| earlier) =
  fmap tidy (latest :| filter ((== 0) . (`mod` stride) . tickOf) earlier)
  where
    stride =
      head' (filter ((<= 240) . (length earlier `div`)) (4 : iterate (2 *) 12))
    head' = \case
      x : _ -> x
      [] -> stepsPerYear
    tidy x =
      foldl'
        (\r c -> maybe r (\figure -> c.set (rounded figure) r) (c.get x))
        (blankAt (tickOf x))
        columns

blankAt :: Int -> Report
blankAt t = blank{time = fromIntegral t / fromIntegral stepsPerYear}

tickOf :: Report -> Int
tickOf x = round (x.time * fromIntegral stepsPerYear)

-- | To five significant digits, because a browser keeps only a few megabytes.
rounded :: Double -> Double
rounded x
  | x == 0 || isNaN x || isInfinite x = x
  | places >= 0 =
      fromIntegral (round (x * 10 ^ places) :: Integer) / 10 ^ places
  | otherwise = fromIntegral (round x :: Integer)
  where
    places = 4 - floor (logBase 10 (abs x)) :: Int

-- * The statistics

-- | A figure of a 'Report', other than the time.
data Column = Column
  { name :: !MisoString
  , get :: !(Report -> Maybe Double)
    -- ^ 'Nothing' if there is no such figure in this game.
  , set :: !(Double -> Report -> Report)
  }

-- | A figure that a kept game lacks is as it is here.
blank :: Report
blank =
  Report
    { time = 0
    , policyRate = 0
    , longRate = 0
    , loanRate = 0
    , centralBankBondShare = 0
    , inflation = 0
    , unemployment = 0
    , outputGap = 0
    , publicDebt = 0
    , deficit = 0
    , publicInterest = 0
    , firmDebt = 0
    , capitalAdequacy = 0
    , creditSupply = 1
    , trust = 0
    , trustInPrices = 0
    , trustInJobs = 0
    , trustInFinance = 0
    , unrestOverBanks = 0
    , unrestOverPrices = 0
    , unrestOverJobs = 0
    , alarm = Quiet
    , debtCredit = 1
    , debtAlarm = Quiet
    , spendingShare = 0
    , taxRate = 0
    , workerRelief = 0
    , ownerRelief = 0
    , investmentSupport = 0
    , publicStake = 0
    , reserveCover = 0
    , emergencyLoans = 0
    , jobGuarantee = 0
    , exchangeRate = 1
    , currentAccount = 0
    , foreignReserves = 0
    , intervention = 0
    , sharePrices = 1
    , landPrices = 1
    , workerIncomeShare = 0
    , workerWealthShare = 0
    , approval = Nothing
    }

columns :: [Column]
columns =
  [ always "policyRate" (.policyRate) \x r -> r{policyRate = x}
  , always "longRate" (.longRate) \x r -> r{longRate = x}
  , always "loanRate" (.loanRate) \x r -> r{loanRate = x}
  , always "centralBankBondShare" (.centralBankBondShare) \x r -> r{centralBankBondShare = x}
  , always "inflation" (.inflation) \x r -> r{inflation = x}
  , always "unemployment" (.unemployment) \x r -> r{unemployment = x}
  , always "outputGap" (.outputGap) \x r -> r{outputGap = x}
  , always "publicDebt" (.publicDebt) \x r -> r{publicDebt = x}
  , always "deficit" (.deficit) \x r -> r{deficit = x}
  , always "publicInterest" (.publicInterest) \x r -> r{publicInterest = x}
  , always "firmDebt" (.firmDebt) \x r -> r{firmDebt = x}
  , always "capitalAdequacy" (.capitalAdequacy) \x r -> r{capitalAdequacy = x}
  , always "creditSupply" (.creditSupply) \x r -> r{creditSupply = x}
  , always "trust" (.trust) \x r -> r{trust = x}
  , always "trustInPrices" (.trustInPrices) \x r -> r{trustInPrices = x}
  , always "trustInJobs" (.trustInJobs) \x r -> r{trustInJobs = x}
  , always "trustInFinance" (.trustInFinance) \x r -> r{trustInFinance = x}
  , always "unrestOverBanks" (.unrestOverBanks) \x r -> r{unrestOverBanks = x}
  , always "unrestOverPrices" (.unrestOverPrices) \x r -> r{unrestOverPrices = x}
  , always "unrestOverJobs" (.unrestOverJobs) \x r -> r{unrestOverJobs = x}
  , always "alarm" (level . (.alarm)) \x r -> r{alarm = alarmAt x}
  , always "debtCredit" (.debtCredit) \x r -> r{debtCredit = x}
  , always "debtAlarm" (level . (.debtAlarm)) \x r -> r{debtAlarm = alarmAt x}
  , always "spendingShare" (.spendingShare) \x r -> r{spendingShare = x}
  , always "taxRate" (.taxRate) \x r -> r{taxRate = x}
  , always "workerRelief" (.workerRelief) \x r -> r{workerRelief = x}
  , always "ownerRelief" (.ownerRelief) \x r -> r{ownerRelief = x}
  , always "investmentSupport" (.investmentSupport) \x r -> r{investmentSupport = x}
  , always "publicStake" (.publicStake) \x r -> r{publicStake = x}
  , always "reserveCover" (.reserveCover) \x r -> r{reserveCover = x}
  , always "emergencyLoans" (.emergencyLoans) \x r -> r{emergencyLoans = x}
  , always "jobGuarantee" (.jobGuarantee) \x r -> r{jobGuarantee = x}
  , always "exchangeRate" (.exchangeRate) \x r -> r{exchangeRate = x}
  , always "currentAccount" (.currentAccount) \x r -> r{currentAccount = x}
  , always "foreignReserves" (.foreignReserves) \x r -> r{foreignReserves = x}
  , always "intervention" (.intervention) \x r -> r{intervention = x}
  , always "sharePrices" (.sharePrices) \x r -> r{sharePrices = x}
  , always "landPrices" (.landPrices) \x r -> r{landPrices = x}
  , always "workerIncomeShare" (.workerIncomeShare) \x r -> r{workerIncomeShare = x}
  , always "workerWealthShare" (.workerWealthShare) \x r -> r{workerWealthShare = x}
  , Column "approval" (.approval) \x r -> r{approval = Just x}
  ]
  where
    always name get = Column name (Just . get)
    level = fromIntegral . fromEnum
    alarmAt x
      | x < 0.5 = Quiet
      | x < 1.5 = Warning
      | otherwise = Emergency

-- * Writing

-- | Raise this if old games cannot be read any more, not even with defaults.
format :: Int
format = 1

encodeSummary :: Summary -> MisoString
encodeSummary s =
  encodePure . object $
    [ "format" .= format
    , "title" .= s.title
    , "choice" .= choiceValue s.conditions
    , "years" .= s.years
    , "trust" .= s.confidence
    ]
      <> ["ending" .= shown why | Just why <- [s.ending]]

encodeDetails :: Details -> MisoString
encodeDetails d =
  encodePure . object $
    [ "format" .= format
    , "decisions" .= map decision d.course.decisions
    , "tick" .= d.course.tick
    , "stand" .= shown d.course.stand
    , "ticks" .= map tickOf instants
    , "statistics" .= object [c.name .= figures | c <- columns, Just figures <- [traverse c.get instants]]
    , "marks" .= [[toJSON (shown m.field), toJSON (shown m.grade), toJSON m.evidence] | m <- d.marks]
    ]
      <> [ "averages" .= [x.meanInflation, x.meanUnemployment, x.tension]
         | Just x <- [d.averages]
         ]
      <> ["state" .= written x | Just x <- [d.state]]
  where
    instants = NonEmpty.toList d.reports
    decision (t, change) =
      toJSON t
        : [ toJSON (toJSON (ms x.setting) : maybe [] (\y -> [toJSON y]) x.level)
          | x <- change
          ]

written :: Keep.Value -> Value
written = \case
  Keep.Nil -> Null
  Keep.Flag x -> Bool x
  Keep.Number x -> Number x
  Keep.Text x -> String (ms x)
  Keep.List xs -> toJSON (map written xs)
  Keep.Record fields ->
    object [ms name .= written x | (name, x) <- Map.toList fields]

choiceValue :: Choice -> Value
choiceValue c =
  object
    [ "venture" .= shown c.venture
    , "mandate" .= shown c.mandate
    , "assignment" .= shown c.assignment
    , "country" .= shown c.country
    , "fluctuating" .= c.fluctuating
    , "eventful" .= c.eventful
    , "trading" .= c.trading
    , "pressing" .= c.pressing
    , "learning" .= c.learning
    , "honeymoon" .= c.honeymoon
    , "debatable" .= c.debatable
    , "gossiping" .= c.gossiping
    , "organised" .= c.organised
    , "doctrine"
        .= object
          [ "taxForesight" .= c.doctrine.taxForesight
          , "riskPremium" .= c.doctrine.riskPremium
          , "budgetRule" .= c.doctrine.budgetRule
          , "composure" .= c.doctrine.composure
          , "foresight" .= c.doctrine.foresight
          ]
    , "mainstream" .= c.mainstream
    , "regime" .= shown c.regime
    , "tenured" .= shown c.tenured
    , "surveying" .= shown c.surveying
    , "seed" .= (fromIntegral c.seedNumber :: Double)
    ]

shown :: Show a => a -> MisoString
shown = ms . show

-- * Reading

decodeSummary :: MisoString -> Maybe Summary
decodeSummary = reading $ withObject "a summary" \o -> do
  current o
  title <- o .:? "title" .!= ""
  conditions <- o .: "choice" >>= choiceFrom
  years <- o .: "years"
  confidence <- o .:? "trust" .!= 0
  ending <- o .:? "ending" >>= traverse (oneOf endings)
  pure Summary{title, conditions, years, confidence, ending}
  where
    endings =
      [Dismissed, Retired, Resigned]
        <> map (Defeated . Overthrown) [minBound .. maxBound]
        <> map (Defeated . BrokenDown) [minBound .. maxBound]

decodeDetails :: MisoString -> Maybe Details
decodeDetails = reading $ withObject "details" \o -> do
  current o
  decisions <- o .: "decisions" >>= traverse decision
  tick <- o .: "tick"
  stand <- o .: "stand" >>= named
  ticks <- o .: "ticks"
  figures <-
    o .: "statistics" >>= withObject "statistics" \table ->
      catMaybes <$> traverse (columnFrom table (length ticks)) columns
  reports <-
    maybe (fail' "no statistics") pure . NonEmpty.nonEmpty $
      [ foldl'
          (flip ($))
          (blankAt t)
          setters
      | (t, setters) <- zip ticks (transpose figures <> repeat [])
      ]
  averages <-
    o .:? "averages" >>= \case
      Just [meanInflation, meanUnemployment, tension] ->
        pure (Just Averages{meanInflation, meanUnemployment, tension})
      _ -> pure Nothing
  marks <- o .:? "marks" .!= [] >>= traverse mark
  state <- fmap kept <$> o .:? "state"
  pure
    Details
      { course = Course{decisions, tick, stand}
      , reports
      , averages
      , marks
      , state
      }
  where
    decision = \case
      t : change ->
        (,)
          <$> parseJSON t
          <*> traverse (\x -> parseJSON x >>= changeFrom) change
      [] -> fail' "a decision without a time"
    changeFrom = \case
      [setting] ->
        (\x -> Change (fromMisoString x) Nothing) <$> parseJSON setting
      [setting, level] ->
        (\x y -> Change (fromMisoString x) (Just y))
          <$> parseJSON setting
          <*> parseJSON level
      _ -> fail' "not a change"
    columnFrom table n c =
      table .:? c.name >>= \case
        Nothing -> pure Nothing
        Just xs
          | length xs == n -> pure (Just (map c.set xs))
          | otherwise -> fail' "a column of another length"
    mark = \case
      [field, grade, evidence] ->
        Mark
          <$> (parseJSON field >>= named)
          <*> (parseJSON grade >>= named)
          <*> parseJSON evidence
      _ -> fail' "not a mark"

kept :: Value -> Keep.Value
kept = \case
  Null -> Keep.Nil
  Bool x -> Keep.Flag x
  Number x -> Keep.Number x
  String x -> Keep.Text (fromMisoString x)
  Array xs -> Keep.List (map kept xs)
  Object fields ->
    Keep.Record
      ( Map.fromList
          [(fromMisoString name, kept x) | (name, x) <- Map.toList fields]
      )

{- | The list of all games, as static/archive.mjs gives it, and the keys of those that this
version cannot read.
-}
decodeShelf :: MisoString -> ([MisoString], [Entry])
decodeShelf input =
  partitionEithers (map sorted (fromMaybe [] (reading parseJSON input)))
  where
    sorted (key, updated, content) = case decodeSummary content of
      Just summary -> Right Entry{key, updated, summary}
      Nothing -> Left key

-- * Carrying games to other browsers

{- | A game that static/archive.mjs put into a file or onto the clipboard, perhaps in
another browser.
-}
data Parcel = Parcel
  { key :: !MisoString
  , updated :: !Double
    -- ^ In milliseconds, as browsers count the time.
  , summary :: !MisoString
    -- ^ As in the archive, but known to be readable, and so are the details.
  , details :: !MisoString
  }
  deriving (Show, Eq)

{- | One game as a text that is short enough to be pasted into a message. Of the statistics
it has only the latest, and the state is less precise. 'unpack' works out the whole game, if it
can.
-}
encodeBrief :: Entry -> Details -> MisoString
encodeBrief x d =
  encodePure . object $
    [ "key" .= x.key
    , "brief" .= True
    , "summary" .= encodeSummary x.summary
    , "details"
        .= encodeDetails
          d{reports = NonEmpty.head d.reports :| [], state = roughly . concise <$> d.state}
    ]

roughly :: Keep.Value -> Keep.Value
roughly = \case
  Keep.Number x -> Keep.Number (rounded x)
  Keep.List xs -> Keep.List (map roughly xs)
  Keep.Record fields -> Keep.Record (fmap roughly fields)
  x -> x

{- | Works out what 'encodeBrief' has left out. If the model has changed since, the earlier
statistics remain unknown, and the state less precise.
-}
completed :: Choice -> Details -> Details
completed choice d = fromMaybe d do
  -- More would take forever.
  guard (d.course.tick <= 200 * stepsPerYear)
  whole <- detailsOf choice <$> retrace (setupOf choice) d.course
  guard (alike (newest whole) (newest d))
  pure whole
  where
    newest x = NonEmpty.head x.reports :| []

{- | The games in a file or a pasted text, and how many more there are that this version
cannot read. 'Nothing' if it is not from this game.
-}
unpack :: MisoString -> Maybe (Int, [Parcel])
unpack input = do
  games <- flip reading input $ withObject "a file" \o -> do
    origin <- o .: "game"
    if origin == ("central-bank-simulator" :: MisoString)
      then o .: "games"
      else fail' "a file of something else"
  let (unreadable, parcels) = partitionEithers (map opened games)
  pure (length unreadable, parcels)
  where
    opened x = maybe (Left ()) Right do
      (brief, p) <- either (const Nothing) Just (parseEither parcel x)
      s <- decodeSummary p.summary
      d <- decodeDetails p.details
      pure
        if brief
          then p{details = encodeDetails (completed s.conditions d)}
          else p
    parcel = withObject "a game" \o -> do
      key <- o .: "key"
      updated <- o .: "updated"
      summary <- o .: "summary"
      details <- o .: "details"
      brief <- o .:? "brief" .!= False
      if not (MS.null key) && MS.all (`elem` ['0' .. '9']) key
        then pure (brief, Parcel{..})
        else fail' "not a key"

-- | A file or a text that the player has given.
data Delivery
  = -- | It is not from this game.
    Unfamiliar
  | Familiar !Receipt
  deriving (Show, Eq)

-- | What became of the games in it, counted.
data Receipt = Receipt
  { added :: !Int
  , replaced :: !Int
    -- ^ The game was already here, but had been played further in the file.
  , untouched :: !Int
    -- ^ The one that was already here is the same or newer.
  , refused :: !Int
    -- ^ There was no room.
  , unreadable :: !Int
  }
  deriving (Show, Eq)

-- | Counts the answers of static/archive.mjs to each of the games that could be read.
receiptFor :: Int -> [MisoString] -> Receipt
receiptFor unreadable answers =
  Receipt
    { added = count "added"
    , replaced = count "replaced"
    , untouched = count "untouched"
    , refused = count "refused"
    , unreadable
    }
  where
    count answer = length (filter (== answer) answers)

choiceFrom :: Value -> Parser Choice
choiceFrom = withObject "a choice" \o -> do
  let known field preset = o .:? field >>= maybe (pure preset) named
  venture <- known "venture" usual.venture
  mandate <- known "mandate" usual.mandate
  assignment <- known "assignment" usual.assignment
  country <- known "country" usual.country
  fluctuating <- o .:? "fluctuating" .!= usual.fluctuating
  eventful <- o .:? "eventful" .!= usual.eventful
  trading <- o .:? "trading" .!= usual.trading
  -- Games from before governments made demands stay as they were.
  pressing <- o .:? "pressing" .!= False
  -- And those from before experience changed the countries.
  learning <- o .:? "learning" .!= False
  -- And those from before new governments were popular at first.
  honeymoon <- o .:? "honeymoon" .!= False
  -- And those from before economists differed.
  debatable <- o .:? "debatable" .!= False
  -- And those from before people argued about the motives of the governor.
  gossiping <- o .:? "gossiping" .!= False
  organised <- o .:? "organised" .!= False
  -- Before there was a choice, everybody behaved as MMT says.
  doctrine <- o .:? "doctrine" >>= maybe (pure former) doctrineFrom
  mainstream <- o .:? "mainstream" .!= False
  -- Games that do not tell are from when regimes did not fall by default.
  regime <- known "regime" Unshakeable
  tenured <- known "tenured" usual.tenured
  surveying <- known "surveying" usual.surveying
  seed <- o .: "seed"
  if seed >= (0 :: Double) && seed < 1e9
    then pure Choice{seedNumber = truncate seed, ..}
    else fail' "not a seed"
  where
    former = leaning 0
    doctrineFrom = withObject "a doctrine" \o -> do
      let part field preset = o .:? field .!= preset
      taxForesight <- part "taxForesight" former.taxForesight
      riskPremium <- part "riskPremium" former.riskPremium
      budgetRule <- part "budgetRule" former.budgetRule
      composure <- part "composure" former.composure
      foresight <- part "foresight" former.foresight
      pure Doctrine{..}

reading :: (Value -> Parser a) -> MisoString -> Maybe a
reading parser input =
  either
    (const Nothing)
    (either (const Nothing) Just . parseEither parser)
    (eitherDecode input)

current :: Object -> Parser ()
current o = do
  found <- o .: "format"
  if found == format then pure () else fail' "another format"

named :: (Show a, Enum a, Bounded a) => MisoString -> Parser a
named = oneOf [minBound .. maxBound]

oneOf :: Show a => [a] -> MisoString -> Parser a
oneOf options wanted =
  maybe
    (fail' ("unknown: " <> wanted))
    pure
    (find ((== wanted) . shown) options)

fail' :: MisoString -> Parser a
fail' = Parser . Left
