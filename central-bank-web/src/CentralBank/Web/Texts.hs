{- | The names, news and stories of the game, which are kept in @texts/ja.yaml@ so
that they can be changed without touching the program.

The file has one section per field of 'Texts'. The keys of a section are the
constructors of its type, and every one of them has to be there, once. Some texts
have blanks such as @{party}@, which the game fills in; 'blanks' lists them.
-}
module CentralBank.Web.Texts
  ( Texts (..)
  , Card (..)
  , Headline (..)
  , Scene (..)
  , Offer (..)
  , Finish (..)
  , Fancy (..)
  , readTexts

    -- * Texts with blanks
  , Key (..)
  , Template
  , fill
  , plain
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Miso.JSON
import Miso.String (MisoString, fromMisoString, ms)

import CentralBank.Assignments (Assignment)
import CentralBank.Bubble (Craze (..))
import CentralBank.Council (Claim)
import CentralBank.Countries (Country, Mandate)
import CentralBank.Disturbance (IncidentKind (..))
import CentralBank.Fiscal (Party)
import CentralBank.Web.Choice (Venture)

data Texts = Texts
  { title :: !MisoString
    -- ^ Of the game. The page's loader reads it, too, for the tab of the browser.
  , ventures :: !(Venture -> Card)
  , mandates :: !(Mandate -> Card)
  , countries :: !(Country -> Card)
  , assignments :: !(Assignment -> Card)
  , parties :: !(Party -> Card)
  , incidents :: !(IncidentKind -> Card)
    -- ^ The name is also the headline.
  , demands :: !(Claim -> Card)
    -- ^ What a government can want from the central bank.
  , headlines :: !(Headline -> Template)
  , fads :: !(NonEmpty Fancy)
    -- ^ What people can become excited about.
  , crazes :: !(Craze -> NonEmpty Template)
    -- ^ Headlines about that, by how far it has gone.
  , scenes :: !(Scene -> Card)
    -- ^ What the player is told in a meeting.
  , offers :: !(Offer -> Template)
  , endings :: !(Finish -> Card)
  , finales :: !(Finish -> Template)
    -- ^ The last headline of the game, next to the extra edition with the ending.
  , pastimes :: !(NonEmpty MisoString)
    -- ^ Light news for quiet times.
  }

-- | Most have one name and one story. Those that are 'varied' may have several.
data Card = Card{name, story :: !(NonEmpty Template)}
  deriving (Show, Eq)

data Fancy = Fancy
  { name :: !MisoString
  , aliases, goods :: ![MisoString]
    -- ^ Other names for it, and what is traded. Maybe none.
  , own :: !(Craze -> [Template])
    -- ^ Headlines that fit nothing else.
  }

data Headline
  = PaymentDecided
  | TaxCutDecided
  | PaymentEnded
  | TaxCutEnded
  | ShortageBegan
  | ShortageEnded
  | BailoutBegan
  | BailoutRepaid
  | BanksFailed
  | ReservesRanShort
  | ReservesRestored
  | ForeignReservesRanLow
  | UnrestSpread
  | EmergencyDeclared
  | DebtDoubted
  | DebtShunned
  | GovernmentFormed
  | DemandMade
  | DemandMet
  | DemandDefied
  | PromiseBroken
  | GovernmentObeyed
  | FirmsGrewBold
  | FirmsGrewWary
  | PricesWatched
  | PricesForgotten
  | MoneyGrewFlighty
  | MoneySettledDown
  | PatienceRanThin
  | PatienceReturned
  | WagesStirred
  | WagesSpread
  | WagesRaged
  | WagesSettled
  deriving (Show, Eq, Enum, Bounded)

data Scene
  = -- | The first meeting, after a predecessor who changed nothing.
    TakingOffice
  | -- | The first meeting, after a predecessor who caused a crisis.
    TakingOverCrisis
  | RegularMeeting
  | ExtraordinaryMeeting
  | WarningMeeting
  | EmergencyMeeting
  | DebtWarningMeeting
  | DebtEmergencyMeeting
  | IncidentMeeting
  | SoftLandingMeeting
  | -- | A wave of wage demands has spread.
    WageMeeting
  | -- | It has reached its height.
    WagePeakMeeting
  | ReformMeeting
  | -- | The government demands something before the budget.
    CouncilMeeting
  deriving (Show, Eq, Enum, Bounded)

-- | Who asks the player to stay for another term.
data Offer = ByPeople | ByGovernment
  deriving (Show, Eq, Enum, Bounded)

data Finish
  = DismissedByPeople
  | DismissedByGovernment
  | Retired
  | Resigned
  | Coup
  | Assassination
  | Revolution
  | RunawayPrices
  | BondMarketVanished
  | DebtRepudiated
  | Ungovernable
  deriving (Show, Eq, Enum, Bounded)

-- | Something that a section of the file is about.
class (Show k, Enum k, Bounded k) => Key k where
  -- | The blanks that the texts about it may have.
  blanks :: k -> [MisoString]
  blanks _ = []

  -- | Whether its card may list several names and stories, to choose from.
  varied :: k -> Bool
  varied _ = False

instance Key Venture
instance Key Mandate
instance Key Country
instance Key Assignment
instance Key Party
instance Key Offer

instance Key Claim where
  blanks _ = ["now", "level"]

instance Key Finish

instance Key IncidentKind where
  blanks = \case
    Mania -> aboutFads
    BubbleBurst -> aboutFads
    _ -> []
  varied = (`elem` [Mania, BubbleBurst])

-- | What texts about a fad can mention.
aboutFads :: [MisoString]
aboutFads = ["name", "alias", "goods"]

instance Key Headline where
  blanks = \case
    PaymentDecided -> ["size"]
    TaxCutDecided -> ["size"]
    GovernmentFormed -> ["party"]
    DemandMade -> ["demand"]
    DemandMet -> ["demand"]
    DemandDefied -> ["demand"]
    _ -> []

instance Key Scene where
  blanks = \case
    TakingOffice -> ["years"]
    TakingOverCrisis -> ["rate"]
    RegularMeeting -> ["number"]
    IncidentMeeting -> ["name", "story"]
    SoftLandingMeeting -> aboutFads
    ReformMeeting -> ["name", "story"]
    CouncilMeeting -> ["party"]
    _ -> []
  varied = (== SoftLandingMeeting)

newtype Template = Template [Piece]
  deriving (Show, Eq)

data Piece = Fixed !MisoString | Blank !MisoString
  deriving (Show, Eq)

-- | Blanks that get no value stay visible.
fill :: [(MisoString, MisoString)] -> Template -> MisoString
fill values (Template pieces) = foldMap piece pieces
  where
    piece = \case
      Fixed x -> x
      Blank x -> maybe ("{" <> x <> "}") id (lookup x values)

-- | A text without blanks.
plain :: Template -> MisoString
plain = fill []

-- * Reading

-- | From JSON, which the build makes of the YAML file. The error says where it is.
readTexts :: MisoString -> Either MisoString Texts
readTexts input = either (Left . ms) (parseEither parseJSON) (decodePure input)

instance FromJSON Texts where
  parseJSON = withObject "the file" $ \file -> do
    let sections =
          [ "title"
          , "ventures"
          , "mandates"
          , "countries"
          , "assignments"
          , "parties"
          , "incidents"
          , "demands"
          , "headlines"
          , "fads"
          , "crazes"
          , "scenes"
          , "offers"
          , "endings"
          , "finales"
          , "pastimes"
          ]
    onlyThese "the file" sections file
    let about
          :: Key k
          => MisoString
          -> (k -> MisoString -> Value -> Parser a)
          -> Parser (k -> a)
        about title entry = file .: title >>= section title entry
    title <- file .: "title" >>= fmap plain . template [] "title"
    ventures <- about "ventures" card
    mandates <- about "mandates" card
    countries <- about "countries" card
    assignments <- about "assignments" card
    parties <- about "parties" card
    incidents <- about "incidents" card
    demands <- about "demands" card
    headlines <- about "headlines" (template . blanks)
    things <- file .: "fads"
    fads <- traverse fancy things >>= some "fads"
    crazes <- file .: "crazes" >>= raves
    scenes <- about "scenes" card
    offers <- about "offers" (template . blanks)
    endings <- about "endings" card
    finales <- about "finales" (template . blanks)
    stories <- file .: "pastimes"
    pastimes <- some "pastimes" stories
    pure Texts{..}

-- | One entry for every constructor, and nothing else.
section
  :: forall k a
   . Key k
  => MisoString
  -> (k -> MisoString -> Value -> Parser a)
  -> Value
  -> Parser (k -> a)
section title entry = withObject title $ \object' -> do
  onlyThese title (map key keys) object'
  entries <-
    traverse
      (\k -> object' .: key k >>= entry k (title <> "." <> key k))
      keys
  pure (\k -> entries !! (fromEnum k - fromEnum (minBound :: k)))
  where
    keys = [minBound .. maxBound] :: [k]
    key = ms . show

some :: MisoString -> [a] -> Parser (NonEmpty a)
some place = maybe (failing place "is empty") pure . NonEmpty.nonEmpty

-- | Headlines that every fad can get. Those about its growth come in steps.
raves :: Value -> Parser (Craze -> NonEmpty Template)
raves = withObject "crazes" $ \object' -> do
  onlyThese
    "crazes"
    ["trending", "began", "heating", "burst", "settled"]
    object'
  let several key = do
        input <- object' .: key
        variants ("crazes." <> key) input >>= some ("crazes." <> key)
  trending <- several "trending"
  began <- several "began"
  burst <- several "burst"
  settled <- several "settled"
  steps <- object' .: "heating"
  heating <-
    traverse
      (\step -> variants "crazes.heating" step >>= some "crazes.heating")
      steps
      >>= some "crazes.heating"
  pure $ \case
    Trending -> trending
    Began -> began
    Overheated n ->
      NonEmpty.toList heating
        !! max 0 (min (length heating - 1) ((n - 1) `div` 2))
    Burst -> burst
    Settled -> settled

fancy :: Value -> Parser Fancy
fancy = withObject "fads" $ \object' -> do
  name <- object' .: "name"
  let place = "fads." <> name
      known =
        [ "name"
        , "aliases"
        , "goods"
        , "trending"
        , "began"
        , "heating"
        , "burst"
        , "settled"
        ]
      optional key = case Map.lookup key object' of
        Nothing -> pure []
        Just input -> variants (place <> "." <> key) input
  case filter (`notElem` known) (Map.keys object') of
    x : _ -> failing place ("has an unknown entry: " <> x)
    [] -> pure ()
  aliases <- object' .: "aliases"
  goods <- object' .: "goods"
  trending <- optional "trending"
  began <- optional "began"
  heating <- optional "heating"
  burst <- optional "burst"
  settled <- optional "settled"
  pure
    Fancy
      { name
      , aliases
      , goods
      , own = \case
          Trending -> trending
          Began -> began
          Overheated _ -> heating
          Burst -> burst
          Settled -> settled
      }

-- | A list of headlines about fads.
variants :: MisoString -> Value -> Parser [Template]
variants place input = parseJSON input >>= traverse (template aboutFads place)

card :: Key k => k -> MisoString -> Value -> Parser Card
card k place = withObject place $ \object' -> do
  onlyThese place ["name", "story"] object'
  let words' key = object' .: key >>= wordings (place <> "." <> key)
  Card <$> words' "name" <*> words' "story"
  where
    wordings at = \case
      Array several
        | varied k ->
            traverse (template (blanks k) at) several >>= some at
        | otherwise -> failing at "can have only one wording"
      single -> pure <$> template (blanks k) at single

template :: [MisoString] -> MisoString -> Value -> Parser Template
template allowed place = withText place $ \input ->
  Template <$> pieces (fromMisoString input)
  where
    pieces input = case break (== '{') input of
      ("", "") -> pure []
      (before, "") -> pure [Fixed (ms before)]
      (before, _ : rest) -> case break (== '}') rest of
        (_, "") -> failing place "has a { without a }"
        (blank, _ : after)
          | ms blank `elem` allowed ->
              ([Fixed (ms before) | before /= ""] <>) . (Blank (ms blank) :)
                <$> pieces after
          | otherwise -> failing place ("cannot use {" <> ms blank <> "}")

onlyThese :: MisoString -> [MisoString] -> Object -> Parser ()
onlyThese place known object' =
  case ( filter (`Map.notMember` object') known
       , filter (`notElem` known) (Map.keys object')
       ) of
    ([], []) -> pure ()
    ([], x : _) -> failing place ("has an unknown entry: " <> x)
    (x : _, _) -> failing place ("lacks an entry: " <> x)

failing :: MisoString -> MisoString -> Parser a
failing place problem = Parser (Left (place <> " " <> problem))
