{-# LANGUAGE DeriveAnyClass #-}

{- | What the statistics office still has to revise, as it is kept for a later version of
the program (docs/DESIGN.md §8.9).
-}
module CentralBank.Glimpse
  ( Glimpse (..)
  , Figures (..)
  , figuresOf
  , withFigures
  )
where

import GHC.Generics (Generic)

import CentralBank.Keep (Keep)
import CentralBank.Report (Report)
import CentralBank.Report qualified as Report
import CentralBank.Survey (Errors)

data Glimpse = Glimpse
  { tick :: !Int
  , figures :: !Figures
  , errors :: !Errors
  , approval :: !(Maybe Double)
    -- ^ What the polls say about the government, if there are any.
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | The true values of the figures that are published late, or with errors.
data Figures = Figures
  { inflation, unemployment, outputGap :: !Double
  , publicDebt, deficit, publicInterest :: !Double
  , firmDebt, publicStake :: !Double
  , workerIncomeShare, workerWealthShare :: !Double
  , currentAccount, landPrices :: !Double
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

figuresOf :: Report -> Figures
figuresOf r =
  Figures
    { inflation = r.inflation
    , unemployment = r.unemployment
    , outputGap = r.outputGap
    , publicDebt = r.publicDebt
    , deficit = r.deficit
    , publicInterest = r.publicInterest
    , firmDebt = r.firmDebt
    , publicStake = r.publicStake
    , workerIncomeShare = r.workerIncomeShare
    , workerWealthShare = r.workerWealthShare
    , currentAccount = r.currentAccount
    , landPrices = r.landPrices
    }

withFigures :: Figures -> Report -> Report
withFigures x r =
  r
    { Report.inflation = x.inflation
    , Report.unemployment = x.unemployment
    , Report.outputGap = x.outputGap
    , Report.publicDebt = x.publicDebt
    , Report.deficit = x.deficit
    , Report.publicInterest = x.publicInterest
    , Report.firmDebt = x.firmDebt
    , Report.publicStake = x.publicStake
    , Report.workerIncomeShare = x.workerIncomeShare
    , Report.workerWealthShare = x.workerWealthShare
    , Report.currentAccount = x.currentAccount
    , Report.landPrices = x.landPrices
    }
