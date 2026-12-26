{- | Everything needed to bring a game back: what the player decided, and when
(docs/DESIGN.md §8.8).

The same setup and the same decisions reproduce the same game, so nothing else has to
be kept. A later version of the model may come to another course, or to a meeting that
was not held before. 'retrace' notices only the latter; whoever keeps a game has to
compare the statistics as well.
-}
module CentralBank.Replay
  ( Course (..)
  , Stand (..)
  , courseOf
  , retrace

    -- * Decisions as changes
  , Change (..)
  , changes
  , amend
  )
where

import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)

import CentralBank.Economy.Dynamics (FiscalInput (..), PolicyInput (..))
import CentralBank.Fiscal (Appeal (..))
import CentralBank.Game
import CentralBank.Simulation (Action (..))

data Course = Course
  { decisions :: ![(Int, [Change])]
    -- ^ With their ticks, in chronological order. Each one is compared with the one before,
    -- and the first with the 'customary' settings.
  , tick :: !Int
    -- ^ When the game was left.
  , stand :: !Stand
  }
  deriving (Show, Eq)

-- | What the game was waiting for when it was left.
data Stand
  = Waiting
  | Running
  | Offered
  | Ended
  | -- | The player resigned.
    Abandoned
  deriving (Show, Eq, Ord, Enum, Bounded)

courseOf :: Game -> Course
courseOf g =
  Course
    { decisions = snd (mapAccumL compared (customary g) (reverse (decisions g)))
    , tick = elapsed g
    , stand = case phase g of
        InMeeting _ -> Waiting
        Underway -> Running
        Reappointed _ -> Offered
        Over Resigned -> Abandoned
        Over _ -> Ended
    }
  where
    compared before (t, action) = (action, (t, changes before action))

-- | 'Nothing' if the course is impossible, so it comes from another version of the model.
retrace :: Setup -> Course -> Maybe Game
retrace chosen course = case begin chosen of
  Left _ -> Nothing
  Right g -> go (customary g) course.decisions g
  where
    go before rest g = case phase g of
      _ | missed -> Nothing
      Over _
        | arrived, course.stand == Ended -> Just g
        | otherwise -> Nothing
      Reappointed _
        | arrived, course.stand == Offered -> Just g
        | arrived, course.stand == Ended -> Just (retire g)
        | otherwise -> go before rest (stay g)
      InMeeting _
        | (_, change) : later <- rest
        , due ->
            let action = amend change before
             in go action later (decide action g)
        | arrived, course.stand == Waiting -> Just g
        | arrived, course.stand == Abandoned -> Just (resign g)
        | otherwise -> Nothing
      Underway
        | due -> go before rest (callMeeting g)
        | arrived -> case course.stand of
            Running -> Just g
            Waiting -> Just (callMeeting g)
            Abandoned -> Just (resign g)
            _ -> Nothing
        | otherwise -> go before rest (advance g)
      where
        now = elapsed g
        next = fst <$> take 1 rest
        due = next == [now]
        missed = any (< now) next || now > course.tick
        arrived = null rest && now == course.tick

-- * Decisions as changes

-- | A new level of one setting. 'Nothing' withdraws a request.
data Change = Change{setting :: !String, level :: !(Maybe Double)}
  deriving (Show, Eq)

changes :: Action -> Action -> [Change]
changes before after =
  [ Change name (get after)
  | (name, get, _) <- settings
  , get before /= get after
  ]

-- | Settings that do not exist any more are ignored.
amend :: [Change] -> Action -> Action
amend change before = foldl' apply before change
  where
    apply action x =
      fromMaybe action $
        lookup
          x.setting
          [(name, set x.level action) | (name, _, set) <- settings]

{- | Every setting of an 'Action'. The names are in the players' browsers: a new setting
needs a new name, and the old ones have to stay. Games from before a setting existed get
its 'customary' level.
-}
settings
  :: [(String, Action -> Maybe Double, Maybe Double -> Action -> Action)]
settings =
  [ policy "policyRate" (.policyRate) (\x p -> p{policyRate = x})
  , policy "bondShareTarget" (.bondShareTarget) (\x p -> p{bondShareTarget = x})
  , policy "reserveRemuneration" (.reserveRemuneration) (\x p -> p{reserveRemuneration = x})
  , policy "capitalRequirement" (.capitalRequirement) (\x p -> p{capitalRequirement = x})
  , policy "emergencyLending" (.emergencyLending) (\x p -> p{emergencyLending = x})
  , policy "intervention" (.intervention) (\x p -> p{intervention = x})
  , wish "spendingShare" (.spendingShare) (\x w -> w{spendingShare = x})
  , wish "taxRate" (.taxRate) (\x w -> w{taxRate = x})
  , wish "workerRelief" (.workerRelief) (\x w -> w{workerRelief = x})
  , wish "ownerRelief" (.ownerRelief) (\x w -> w{ownerRelief = x})
  , wish "bankSupport" (.bankSupport) (\x w -> w{bankSupport = x})
  , wish "investmentSupport" (.investmentSupport) (\x w -> w{investmentSupport = x})
  , wish "jobGuarantee" (.jobGuarantee) (\x w -> w{jobGuarantee = x})
  , request "askedSpending" (.askedSpending) (\x a -> a{askedSpending = x})
  , request "askedTaxes" (.askedTaxes) (\x a -> a{askedTaxes = x})
  , request "askedBankSupport" (.askedBankSupport) (\x a -> a{askedBankSupport = x})
  , request "pledging" (Just . fromIntegral . fromEnum . (.pledging)) (\x a -> a{pledging = maybe False (> 0) x})
  ]
  where
    policy
      :: String
      -> (PolicyInput -> Double)
      -> (Double -> PolicyInput -> PolicyInput)
      -> (String, Action -> Maybe Double, Maybe Double -> Action -> Action)
    policy name get set =
      ( name
      , \action -> Just (get action.policy)
      , \x action -> maybe action (\y -> action{policy = set y action.policy}) x
      )
    wish
      :: String
      -> (FiscalInput -> Double)
      -> (Double -> FiscalInput -> FiscalInput)
      -> (String, Action -> Maybe Double, Maybe Double -> Action -> Action)
    wish name get set =
      ( name
      , \action -> Just (get action.wishes)
      , \x action -> maybe action (\y -> action{wishes = set y action.wishes}) x
      )
    request
      :: String
      -> (Appeal -> Maybe Double)
      -> (Maybe Double -> Appeal -> Appeal)
      -> (String, Action -> Maybe Double, Maybe Double -> Action -> Action)
    request name get set =
      ( name
      , \action -> get action.appeal
      , \x action -> action{appeal = set x action.appeal}
      )
