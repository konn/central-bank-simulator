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
import CentralBank.Countries (Country, Mandate)
import CentralBank.Disturbance (IncidentKind)
import CentralBank.Fiscal (Party)
import CentralBank.Web.Model (Venture)

data Texts = Texts
  { ventures :: !(Venture -> Card)
  , mandates :: !(Mandate -> Card)
  , countries :: !(Country -> Card)
  , assignments :: !(Assignment -> Card)
  , parties :: !(Party -> Card)
  , incidents :: !(IncidentKind -> Card)
    -- ^ The name is also the headline.
  , headlines :: !(Headline -> Template)
  , scenes :: !(Scene -> Card)
    -- ^ What the player is told in a meeting.
  , offers :: !(Offer -> Template)
  , endings :: !(Finish -> Card)
  , finales :: !(Finish -> Template)
    -- ^ The last headline of the game, next to the extra edition with the ending.
  , pastimes :: !(NonEmpty MisoString)
    -- ^ Light news for quiet times.
  }

data Card = Card{name, story :: !Template}
  deriving (Show, Eq)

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
  | GovernmentFormed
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
  | IncidentMeeting
  | ReformMeeting
  deriving (Show, Eq, Enum, Bounded)

-- | Who asks the player to stay for another term.
data Offer = ByPeople | ByGovernment
  deriving (Show, Eq, Enum, Bounded)

data Finish
  = DismissedByPeople
  | DismissedByGovernment
  | Retired
  | Coup
  | Assassination
  | Revolution
  | RunawayPrices
  | BondMarketVanished
  | Ungovernable
  deriving (Show, Eq, Enum, Bounded)

-- | Something that a section of the file is about.
class (Show k, Enum k, Bounded k) => Key k where
  -- | The blanks that the texts about it may have.
  blanks :: k -> [MisoString]
  blanks _ = []

instance Key Venture
instance Key Mandate
instance Key Country
instance Key Assignment
instance Key Party
instance Key IncidentKind
instance Key Offer
instance Key Finish

instance Key Headline where
  blanks = \case
    PaymentDecided -> ["size"]
    TaxCutDecided -> ["size"]
    GovernmentFormed -> ["party"]
    _ -> []

instance Key Scene where
  blanks = \case
    TakingOffice -> ["years"]
    TakingOverCrisis -> ["rate"]
    RegularMeeting -> ["number"]
    IncidentMeeting -> ["name", "story"]
    ReformMeeting -> ["name", "story"]
    _ -> []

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
          [ "ventures"
          , "mandates"
          , "countries"
          , "assignments"
          , "parties"
          , "incidents"
          , "headlines"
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
          -> ([MisoString] -> MisoString -> Value -> Parser a)
          -> Parser (k -> a)
        about title entry = file .: title >>= section title entry
    ventures <- about "ventures" card
    mandates <- about "mandates" card
    countries <- about "countries" card
    assignments <- about "assignments" card
    parties <- about "parties" card
    incidents <- about "incidents" card
    headlines <- about "headlines" template
    scenes <- about "scenes" card
    offers <- about "offers" template
    endings <- about "endings" card
    finales <- about "finales" template
    stories <- file .: "pastimes"
    pastimes <-
      maybe (failing "pastimes" "is empty") pure (NonEmpty.nonEmpty stories)
    pure Texts{..}

-- | One entry for every constructor, and nothing else.
section
  :: forall k a
   . Key k
  => MisoString
  -> ([MisoString] -> MisoString -> Value -> Parser a)
  -> Value
  -> Parser (k -> a)
section title entry = withObject title $ \object' -> do
  onlyThese title (map key keys) object'
  entries <-
    traverse
      (\k -> object' .: key k >>= entry (blanks k) (title <> "." <> key k))
      keys
  pure (\k -> entries !! (fromEnum k - fromEnum (minBound :: k)))
  where
    keys = [minBound .. maxBound] :: [k]
    key = ms . show

card :: [MisoString] -> MisoString -> Value -> Parser Card
card allowed place = withObject place $ \object' -> do
  onlyThese place ["name", "story"] object'
  Card
    <$> (object' .: "name" >>= template allowed (place <> ".name"))
    <*> (object' .: "story" >>= template allowed (place <> ".story"))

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
