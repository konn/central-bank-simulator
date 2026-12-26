-- | The Miso component: runs the pure model of "CentralBank.Web.Model" in a browser.
module CentralBank.Web.App (app) where

import Control.Concurrent (threadDelay)
import Data.Foldable (for_, traverse_)
import Data.List (find)
import Miso (App, Component (mount, mountPoint), Effect, component, io, io_)
import Miso.DSL (fromJSValUnchecked, jsg, toJSVal, (#))
import Miso.Random (newStdGen, next)
import Miso.State (get, put)
import Miso.String (MisoString)

import CentralBank.Web.Archive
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
    Mounted -> do
      -- Only the seed of the first game is random; the player sees and can change it.
      io (ChooseSeed . fromFraction . fst . next <$> newStdGen)
      io recall
    Start -> io (Filed <$> asking "newKey" [])
    Open key ->
      io (maybe (discard key) (pure . uncurry Opened) =<< fetch old.archive key)
    Leave -> io do
      traverse_ keep (filing message old)
      telling "leave" []
      Listed <$> shelf
    Erase | Reviewing r <- old.screen -> io (discard r.entry.key)
    _ -> for_ (filing message new) (io_ . keep)
  where
    fromFraction x = 1 + truncate (x * 999999)

-- * The archive, which static/archive.mjs keeps

-- | The list of games, and the one that was interrupted when the page was closed.
recall :: IO Message
recall = do
  games <- shelf
  key <- asking "current" []
  Recalled games <$> fetch games key

shelf :: IO [Entry]
shelf = do
  (unreadable, games) <- decodeShelf <$> asking "list" []
  for_ unreadable \key -> telling "remove" [key]
  pure games

fetch :: [Entry] -> MisoString -> IO (Maybe (Entry, Details))
fetch games key = case find ((== key) . (.key)) games of
  Nothing -> pure Nothing
  Just entry -> fmap (entry,) . decodeDetails <$> asking "details" [key]

discard :: MisoString -> IO Message
discard key = telling "remove" [key] *> (Listed <$> shelf)

keep :: Filing -> IO ()
keep x = do
  arguments <-
    (<>)
      <$> traverse
        toJSVal
        [x.key, encodeSummary x.summary, foldMap encodeDetails x.details]
      <*> ((: []) <$> toJSVal x.unfinished)
  archive <- jsg "centralBankArchive"
  () <$ (archive # "write") arguments

asking :: MisoString -> [MisoString] -> IO MisoString
asking name arguments = do
  archive <- jsg "centralBankArchive"
  fromJSValUnchecked =<< (archive # name) arguments

telling :: MisoString -> [MisoString] -> IO ()
telling name arguments = do
  archive <- jsg "centralBankArchive"
  () <$ (archive # name) arguments
