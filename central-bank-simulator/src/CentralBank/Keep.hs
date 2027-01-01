{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE UndecidableInstances #-}

{- | Values that outlive the program, and how to read them in a later version of it
(docs/DESIGN.md §8.9).

Everything has a name in the kept data: the name of the field or of the constructor. What
is not there, or makes no sense any more, is taken from a fallback. The fallback is lazy,
so that nobody has to work it out if nothing is missing.

Since the names are in the players' browsers, renaming a field is a change of the format.
The tests compare the names with a list, and "CentralBank.Revival" has the conversions.
-}
module CentralBank.Keep
  ( Value (..)
  , Keep (..)
  , recallAll
  , field
  )
where

import Control.Applicative ((<|>))
import Data.Bits (shiftL, (.|.))
import Data.Char (digitToInt, intToDigit, isHexDigit)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Word (Word64)
import GHC.Generics
import Numeric (showIntAtBase)
import System.Random.SplitMix (SMGen, seedSMGen', unseedSMGen)

-- | What can be written into any file.
data Value
  = Nil
  | Flag !Bool
  | Number !Double
  | Text !String
  | List ![Value]
  | Record ![(String, Value)]
  deriving (Show, Eq)

class Keep a where
  keep :: a -> Value

  -- | Given the fallback, and what has been kept, if anything. With a fallback, the
  -- result is never 'Nothing'.
  recall :: Maybe a -> Maybe Value -> Maybe a

  default keep :: (Generic a, KeepRep (Rep a)) => a -> Value
  keep = keepRep . from
  default recall
    :: (Generic a, KeepRep (Rep a)) => Maybe a -> Maybe Value -> Maybe a
  recall fallback = fmap to . recallRep (from <$> fallback)

-- | Read something of which nothing may be missing.
recallAll :: Keep a => Value -> Maybe a
recallAll = recall Nothing . Just

field :: String -> Value -> Maybe Value
field name = \case
  Record entries -> lookup name entries
  _ -> Nothing

-- * Simple values

instance Keep Double where
  keep x
    | isNaN x || isInfinite x = Nil
    | otherwise = Number x
  recall fallback = \case
    Just (Number x) | not (isNaN x || isInfinite x) -> Just x
    _ -> fallback

instance Keep Int where
  keep = Number . fromIntegral
  recall fallback = \case
    Just (Number x) | abs x < 1e15, x == fromIntegral n -> Just n
      where
        n = round x
    _ -> fallback

instance Keep Bool where
  keep = Flag
  recall fallback = \case
    Just (Flag x) -> Just x
    _ -> fallback

-- | The algorithm is part of it, because other ones cannot go on with its numbers.
instance Keep SMGen where
  keep gen = Text ("splitmix:" <> hex a <> ":" <> hex b)
    where
      (a, b) = unseedSMGen gen
      hex :: Word64 -> String
      hex x = showIntAtBase 16 intToDigit x ""
  recall fallback = \case
    Just (Text text)
      | ("splitmix", ':' : rest) <- break (== ':') text
      , (a, ':' : b) <- break (== ':') rest ->
          (curry seedSMGen' <$> word a <*> word b) <|> fallback
    _ -> fallback
    where
      word digits
        | not (null digits)
        , length digits <= 16
        , all isHexDigit digits =
            Just
              ( foldl'
                  (\n c -> n `shiftL` 4 .|. fromIntegral (digitToInt c))
                  0
                  digits
                  :: Word64
              )
        | otherwise = Nothing

-- | 'Nothing' is kept, too: that something is not there differs from not knowing it.
instance Keep a => Keep (Maybe a) where
  keep = maybe Nil keep
  recall fallback = \case
    Just Nil -> Just Nothing
    Just x | Just y <- recallAll x -> Just (Just y)
    _ -> fallback

-- | Elements that cannot be read are left out.
instance Keep a => Keep [a] where
  keep = List . map keep
  recall fallback = \case
    Just (List xs) -> Just (mapMaybe recallAll xs)
    _ -> fallback

instance Keep a => Keep (NonEmpty a) where
  keep = keep . NonEmpty.toList
  recall fallback x = (recall Nothing x >>= NonEmpty.nonEmpty) <|> fallback

instance (Keep a, Keep b) => Keep (a, b) where
  keep (a, b) = List [keep a, keep b]
  recall fallback = \case
    Just (List [a, b]) | Just x <- (,) <$> recallAll a <*> recallAll b -> Just x
    _ -> fallback

-- * Records and choices

class KeepRep f where
  keepRep :: f p -> Value
  recallRep :: Maybe (f p) -> Maybe Value -> Maybe (f p)

instance KeepRep f => KeepRep (D1 c f) where
  keepRep (M1 x) = keepRep x
  recallRep fallback = fmap M1 . recallRep (unM1 <$> fallback)

-- | A record. Every field has a fallback of its own.
instance Fields f => KeepRep (C1 c f) where
  keepRep (M1 x) = Record (fields x)
  recallRep fallback kept =
    M1 <$> recallFields (unM1 <$> fallback) (\name -> kept >>= field name)

-- | A choice with its details. It is known completely, or not at all.
instance (Choices f, Choices g) => KeepRep (f :+: g) where
  keepRep x = case choice x of
    (name, []) -> Text name
    (name, details) -> List (Text name : details)
  recallRep fallback kept = (kept >>= chosen) <|> fallback
    where
      chosen = \case
        Text name -> choose name []
        List (Text name : details) -> choose name details
        _ -> Nothing

class Fields f where
  fields :: f p -> [(String, Value)]
  recallFields :: Maybe (f p) -> (String -> Maybe Value) -> Maybe (f p)

instance (Fields f, Fields g) => Fields (f :*: g) where
  fields (x :*: y) = fields x <> fields y
  recallFields fallback look =
    (:*:)
      <$> recallFields ((\(x :*: _) -> x) <$> fallback) look
      <*> recallFields ((\(_ :*: y) -> y) <$> fallback) look

instance (Selector s, Keep a) => Fields (S1 s (K1 i a)) where
  fields x@(M1 (K1 y)) = [(selName x, keep y)]
  recallFields fallback look =
    M1 . K1
      <$> recall
        ((\(M1 (K1 x)) -> x) <$> fallback)
        (look (selName (M1 Proxy :: S1 s Proxy ())))

class Choices f where
  choice :: f p -> (String, [Value])
  choose :: String -> [Value] -> Maybe (f p)

instance (Choices f, Choices g) => Choices (f :+: g) where
  choice = \case
    L1 x -> choice x
    R1 x -> choice x
  choose name details =
    (L1 <$> choose name details) <|> (R1 <$> choose name details)

instance (Constructor c, Details f) => Choices (C1 c f) where
  choice x@(M1 y) = (conName x, details' y)
  choose name given
    | name == conName (M1 Proxy :: C1 c Proxy ())
    , Just (x, []) <- recallDetails given =
        Just (M1 x)
    | otherwise = Nothing

class Details f where
  details' :: f p -> [Value]
  recallDetails :: [Value] -> Maybe (f p, [Value])

instance Details U1 where
  details' U1 = []
  recallDetails rest = Just (U1, rest)

instance (Details f, Details g) => Details (f :*: g) where
  details' (x :*: y) = details' x <> details' y
  recallDetails given = do
    (x, rest) <- recallDetails given
    (y, rest') <- recallDetails rest
    pure (x :*: y, rest')

instance Keep a => Details (S1 s (K1 i a)) where
  details' (M1 (K1 x)) = [keep x]
  recallDetails = \case
    x : rest -> (\y -> (M1 (K1 y), rest)) <$> recallAll x
    [] -> Nothing
