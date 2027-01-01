-- | The Miso component: runs the pure model of "CentralBank.Web.Model" in a browser.
module CentralBank.Web.App (app) where

import Control.Concurrent (threadDelay)
import Data.Foldable (for_, traverse_)
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Traversable (for)
import Miso
  ( App
  , Component (mount, mountPoint, subs)
  , Effect
  , component
  , emptyDecoder
  , io
  , io_
  )
import Miso.DSL (fromJSValUnchecked, jsg, toJSVal, (#))
import Miso.Random (newStdGen, next)
import Miso.State (get, put)
import Miso.String (MisoString, ms)
import Miso.Subscription.Window (windowSub)

import CentralBank.Web.Archive
import CentralBank.Web.Model
import CentralBank.Web.Texts (Texts)
import CentralBank.Web.Theme (themeFrom, themeKey)
import CentralBank.Web.View (view)

app :: Texts -> App Model Message
app texts =
  (component initial update (view texts))
    { mount = Just Mounted
    , mountPoint = Just "game"
    , subs =
        [ windowSub "central-bank-delivery" emptyDecoder (const Delivered)
        , windowSub "central-bank-copied" emptyDecoder (const (Copied True))
        , windowSub "central-bank-not-copied" emptyDecoder (const (Copied False))
        ]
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
      io (SetTheme . themeFrom <$> asking theThemes "current" [])
      io (Paced . decodePace <$> asking theArchive "pace" [])
      io recall
    Recalled games _ -> do
      secure new
      io_ (strengthen games)
    Resume -> secure new
    SetTheme theme -> io_ (telling theThemes "choose" [themeKey theme])
    SetSpeed _ -> remember new
    SetCadence _ -> remember new
    HeedIncidents _ -> remember new
    Start -> io (Filed <$> asking theArchive "newKey" [])
    Open key ->
      -- What cannot be read is not offered again, but a later version may read it.
      io do
        found <- fetch old.archive key
        pure case found of
          Nothing -> Listed (filter ((/= key) . (.key)) old.archive)
          Just (entry, details) -> Opened entry details
    Leave -> io do
      traverse_ keep (filing message old)
      telling theArchive "leave" []
      Listed <$> shelf
    Export -> io_ (telling theArchive "export" [])
    Delivered -> io (uncurry Unpacked <$> receive)
    Erase | Reviewing r <- old.screen -> io (discard r.entry.key)
    _ -> for_ (filing message new) (io_ . keep)
  where
    -- A guess must not replace the only copy of what the player has done.
    secure new = case new.screen of
      Playing s
        | s.rebuilt
        , Just key <- s.file ->
            io_ (telling theArchive "backUp" [key])
      _ -> pure ()
    remember new = io_ (telling theArchive "setPace" [encodePace new.pace])
    fromFraction x = 1 + truncate (x * 999999)

-- * The archive, which static/archive.mjs keeps

-- | The list of games, and the one that was interrupted when the page was closed.
recall :: IO Message
recall = do
  games <- shelf
  key <- asking theArchive "current" []
  Recalled games <$> fetch games key

shelf :: IO [Entry]
shelf = snd . decodeShelf <$> asking theArchive "list" []

{- | Add the state to the games that were kept without it, while this version can still work
it out (docs/DESIGN.md §8.9). Each game is tried only once.
-}
strengthen :: [Entry] -> IO ()
strengthen games =
  for_ [x | x <- games, isNothing x.summary.ending] \x -> do
    before <- asking theArchive "untried" [x.key]
    for_ (decodeDetails before) \d -> do
      -- The player must not notice.
      threadDelay 500000
      telling
        theArchive
        "improve"
        [ x.key
        , before
        , foldMap encodeDetails (strengthened x.summary.conditions d)
        ]

fetch :: [Entry] -> MisoString -> IO (Maybe (Entry, Details))
fetch games key = case find ((== key) . (.key)) games of
  Nothing -> pure Nothing
  Just entry ->
    fmap (entry,) . decodeDetails <$> asking theArchive "details" [key]

-- | Puts the games that the player has chosen or pasted into the archive.
receive :: IO (Delivery, [Entry])
receive = do
  contents <- unpack <$> asking theArchive "delivered" []
  delivery <- case contents of
    Nothing -> pure Unfamiliar
    Just (unreadable, parcels) ->
      Familiar . receiptFor unreadable <$> for parcels \p ->
        asking theArchive "take" [p.key, ms p.updated, p.summary, p.details]
  (delivery,) <$> shelf

discard :: MisoString -> IO Message
discard key = telling theArchive "remove" [key] *> (Listed <$> shelf)

keep :: Filing -> IO ()
keep x = do
  arguments <-
    (<>)
      <$> traverse
        toJSVal
        [x.key, encodeSummary x.summary, foldMap encodeDetails x.details]
      <*> ((: []) <$> toJSVal x.unfinished)
  archive <- jsg theArchive
  () <$ (archive # "write") arguments

-- * Calling the scripts of the page

-- | The global objects of static/archive.mjs and static/theme.js.
theArchive, theThemes :: MisoString
theArchive = "centralBankArchive"
theThemes = "centralBankTheme"

asking :: MisoString -> MisoString -> [MisoString] -> IO MisoString
asking script name arguments = do
  object <- jsg script
  fromJSValUnchecked =<< (object # name) arguments

telling :: MisoString -> MisoString -> [MisoString] -> IO ()
telling script name arguments = do
  object <- jsg script
  () <$ (object # name) arguments
