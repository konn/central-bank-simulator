-- | What the player picks before a game.
module CentralBank.Web.Choice
  ( Choice (..)
  , Venture (..)
  , usual
  , trades
  , setupOf
  )
where

import Data.Word (Word64)

import CentralBank.Assignments
import CentralBank.Countries hiding (learning, trading)
import CentralBank.Countries qualified as Countries
import CentralBank.Disturbance (ordinary, still, uneventful)
import CentralBank.Economy (Regime (..))
import CentralBank.Economy.Params (Doctrine, leaning)
import CentralBank.Game (Setup (..), Tenure (..))
import CentralBank.Random (Seed (..))
import CentralBank.Survey (Precision (..))

data Venture
  = -- | Any country under any conditions, all of them known.
    FreePlay
  | -- | A country with hidden traits, under fixed conditions.
    Assigned
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | What the player picks before a game.
data Choice = Choice
  { venture :: !Venture
  , mandate :: !Mandate
  , assignment :: !Assignment
  , country :: !Country
  , fluctuating :: !Bool
  , eventful :: !Bool
    -- ^ Whether incidents escalate and bubbles grow. Only if the economy fluctuates.
  , trading :: !Bool
    -- ^ Whether the country of the sandbox trades with others. Those of the scenarios do.
  , pressing :: !Bool
    -- ^ Whether a government that listens to the governor also makes demands.
  , learning :: !Bool
    -- ^ Whether experience changes the nature of the country.
  , honeymoon :: !Bool
    -- ^ Whether a new government is popular at first. Only games from before that was so
    -- go on without it.
  , debatable :: !Bool
  , gossiping :: !Bool
    -- ^ Whether economists differ about the right policy rate. The same holds for it.
  , organised :: !Bool
    -- ^ Whether workers may begin waves of wage demands. The same holds for it.
  , doctrine :: !Doctrine
    -- ^ How far the country of the sandbox follows standard economics. Scenarios hide theirs.
    -- Kept games that do not tell are from when this began at 0.
  , mainstream :: !Bool
    -- ^ Whether standard economics was what the player was offered at first. Games from
    -- before that began with MMT, which the next game should not inherit unasked.
  , regime :: !Regime
  , tenured :: !Tenure
  , surveying :: !Precision
  , seedNumber :: !Word64
  }
  deriving (Show, Eq)

{- | What is offered at first. A kept game from before a condition existed gets it from here,
unless "CentralBank.Web.Archive" says otherwise.

People mostly follow standard economics, but not to the letter.
-}
usual :: Choice
usual =
  Choice
    { venture = FreePlay
    , mandate = CentralBankWithInfluence
    , assignment = IndebtedState
    , country = Ordinary
    , fluctuating = True
    , eventful = True
    , trading = True
    , pressing = True
    , learning = True
    , honeymoon = True
    , debatable = True
    , gossiping = True
    , organised = True
    , doctrine = leaning 0.7
    , mainstream = True
    , regime = Overthrowable
    , tenured = Terms
    , surveying = Surveyed
    , seedNumber = 1
    }

-- | Whether the country trades with others, which the player always knows.
trades :: Choice -> Bool
trades c = case c.venture of
  Assigned -> True
  FreePlay -> c.trading

setupOf :: Choice -> Setup
setupOf c = case c.venture of
  Assigned ->
    Setup
      { scenario = conditioned (assign c.assignment c.mandate seed)
      , seed
      , tenure = Terms
      , precision = Surveyed
      }
  FreePlay ->
    Setup
      { scenario =
          conditioned . following c.doctrine . (if c.trading then Countries.trading else id) $
            sandbox
              c.country
              c.mandate
              ( case (c.fluctuating, c.eventful) of
                  (False, _) -> still
                  (True, False) -> uneventful ordinary
                  (True, True) -> ordinary
              )
              c.regime
      , seed
      , tenure = c.tenured
      , precision = c.surveying
      }
  where
    conditioned =
      (if c.pressing then bargaining else id)
        . (if c.learning then Countries.learning else id)
        . (if c.honeymoon then welcoming else id)
        . (if c.debatable then debating else id)
        . (if c.gossiping then gossipy else id)
        . (if c.organised then organising else id)
    seed = Seed c.seedNumber
