-- | The Miso component: runs the pure model of "CentralBank.Web.Model" in a browser.
module CentralBank.Web.App (app) where

import Control.Concurrent (threadDelay)
import Data.Foldable (for_)
import Miso (App, Component (mount, mountPoint), Effect, component, io)
import Miso.Random (newStdGen, next)
import Miso.State (get, put)

import CentralBank.Web.Model
import CentralBank.Web.Texts (Texts)
import CentralBank.Web.View (view)

app :: Texts -> App Model Message
app texts =
  (component initial update (view texts))
    { mount = Just Mounted
    , mountPoint = Just "game"
    }

update :: Message -> Effect context props Model Message
update message = do
  old <- get
  let new = respond message old
  put new
  if new.beat == old.beat
    then pure ()
    else for_ (nextBeat new) \(seconds, tick) ->
      io (tick <$ threadDelay (round (seconds * 1000000)))
  case message of
    -- Only the seed of the first game is random; the player sees and can change it.
    Mounted -> io (ChooseSeed . fromFraction . fst . next <$> newStdGen)
    _ -> pure ()
  where
    fromFraction x = 1 + truncate (x * 999999)
