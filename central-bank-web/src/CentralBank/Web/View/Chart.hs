{- | Line charts of anything that has a time.

All charts share one crosshair: pointing at a year in one of them shows the
values of that moment in the legends of all. The moment itself is named on the
horizontal axis: in the caption it could wrap the legend and move the drawing.
-}
module CentralBank.Web.View.Chart
  ( Chart (..)
  , Series (..)
  , Label (..)
  , labelText
  , chart
  , chartWith
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Miso (View, text)
import Miso.Html.Element qualified as H
import Miso.Html.Event qualified as HE
import Miso.Html.Property qualified as HP
import Miso.String (MisoString, ms)
import Miso.String qualified as MS
import Miso.Svg.Element qualified as S
import Miso.Svg.Property qualified as SP

import CentralBank.Economy (stepsPerYear)
import CentralBank.Web.Model (Message (..))
import CentralBank.Web.View.Axis (gridLines)
import CentralBank.Web.View.Glossary (Term, term, termName)
import CentralBank.Web.View.Words (date, fixed)

data Chart a = Chart
  { title :: !MisoString
  , unit :: !MisoString
  , series :: ![Series a]
  , reference :: !(Maybe (Double, MisoString))
    -- ^ A level worth comparing with, and what it is.
  , atLeast :: !(Double, Double)
    -- ^ The vertical axis always covers this interval.
  }

-- | Values are in the unit of the chart.
data Series a = Series
  { subject :: !Label
  , value :: !(a -> Maybe Double)
    -- ^ The line has a gap where there is no value.
  , delay :: !Int
    -- ^ Time steps until a value is published. Nothing is drawn before that.
  }

data Label
  = -- | With an explanation on demand.
    Explained !Term
  | Plain !MisoString

labelText :: Label -> MisoString
labelText = \case
  Explained x -> termName x
  Plain name -> name

-- The coordinate system of the drawing.
width, height, left, right, top, bottom :: Double
width = 480
height = 190
left = 40
right = 470
top = 8
bottom = 166

chart
  :: (a -> Double)
  -- ^ When something was.
  -> Double
  -- ^ How many years to show at most.
  -> NonEmpty a
  -- ^ Newest first.
  -> Maybe Double
  -- ^ The time pointed at.
  -> Chart a
  -> View context props model Message
chart = chartWith (const [])

-- | Puts something behind the title of the chart.
chartWith
  :: (Chart a -> [View context props model Message])
  -> (a -> Double)
  -> Double
  -> NonEmpty a
  -> Maybe Double
  -> Chart a
  -> View context props model Message
chartWith extra timeOf windowYears reports pointedAt c =
  H.figure_
    [HP.class_ "chart"]
    [ H.figcaption_
        []
        [ H.h3_ [] ([text c.title, H.small_ [] [text c.unit]] <> extra c)
        , H.ul_
            [HP.class_ "legend"]
            [ H.li_
                []
                [ H.span_ [HP.class_ ("key s" <> ms n)] []
                , case s.subject of
                    Explained x -> term x
                    Plain name -> H.span_ [] [text name]
                , H.b_ [] [text (maybe "—" (fixed 1) (s.value shown))]
                ]
            | (n, s) <- numbered
            ]
        ]
    , S.svg_
        [ SP.viewBox_ (MS.unwords (map number [0, 0, width, height]))
        , HP.role_ "img"
        , HP.aria_ "label" (c.title <> "の推移。数値は下の表にもあります")
        ]
        ( map horizontal rows
            <> map vertical years
            <> foldMap referenceLine c.reference
            <> [line "inauguration" (across 0) top (across 0) bottom | begins < 0]
            <> [ S.path_
                   [HP.class_ ("line s" <> ms n), SP.d_ (path s)]
               | (n, s) <- numbered
               ]
            <> [ S.circle_
                   [ HP.class_ ("dot s" <> ms n)
                   , SP.cx_ (number (across at))
                   , SP.cy_ (number (up v))
                   , SP.r_ "4"
                   ]
               | (n, s) <- numbered
               , Just (at, v) <- [latest (timeOf shown) s]
               ]
            <> (if isJust pointedAt then crosshair (timeOf shown) else [])
            <> map target [0 .. slots - 1]
        )
    ]
  where
    numbered = zip [1 :: Int ..] c.series
    now = timeOf (NonEmpty.head reports)
    begins = max (timeOf (NonEmpty.last reports)) (now - windowYears)
    visible = NonEmpty.takeWhile ((>= begins) . timeOf) reports
    shown = case pointedAt of
      Nothing -> NonEmpty.head reports
      Just t -> case dropWhile ((> t) . timeOf) visible of
        x : _ -> x
        [] -> NonEmpty.head reports

    published s =
      [ (timeOf x, v)
      | x <- visible
      , timeOf x
          <= now - fromIntegral s.delay / fromIntegral stepsPerYear + 1e-9
      , Just v <- [s.value x]
      ]
    latest t s = case dropWhile ((> t) . fst) (published s) of
      x : _ -> Just x
      [] -> Nothing

    -- Scales.
    values = [v | s <- c.series, (_, v) <- published s]
    rows =
      gridLines
        (minimum (fst c.atLeast : values))
        (maximum (snd c.atLeast : values))
    (lowest, highest) = (minimum rows, maximum rows)
    across t = left + (t - begins) / windowYears * (right - left)
    up v = bottom - (v - lowest) / (highest - lowest) * (bottom - top)

    path s =
      "M"
        <> MS.intercalate
          "L"
          [ number (across t) <> " " <> number (up v)
          | (t, v) <- published s
          ]

    -- Decoration.
    horizontal v =
      S.g_
        [HP.class_ (if v == 0 then "grid zero" else "grid")]
        [ line "" left (up v) right (up v)
        , S.text_
            [SP.x_ (number (left - 6)), SP.y_ (number (up v + 4)), HP.class_ "row"]
            [text (fixed (if highest - lowest < 4 then 1 else 0) v)]
        ]
    years =
      [ step * fromIntegral n
      | n <-
          [ ceiling (begins / step)
            .. floor ((begins + windowYears) / step) :: Int
          ]
      ]
    step = if windowYears > 20 then 5 else 2
    vertical y =
      S.text_
        [ SP.x_ (number (across y))
        , SP.y_ (number (bottom + 17))
        , HP.class_ "column"
        ]
        [text (if y == 0 then "就任" else signedYear y <> "年")]
    signedYear y = if y < 0 then "−" <> fixed 0 (-y) else fixed 0 y
    referenceLine (v, label) =
      [ line "reference" left (up v) right (up v)
      , S.text_
          [SP.x_ (number right), SP.y_ (number (up v - 5)), HP.class_ "reference"]
          [text label]
      ]
    -- The label covers the years below it, and never leaves the drawing.
    crosshair t =
      [ line "crosshair" (across t) top (across t) bottom
      , S.rect_
          [ HP.class_ "moment"
          , SP.x_ (number (middle - momentWidth / 2))
          , SP.y_ (number (bottom + 4))
          , HP.width_ (number momentWidth)
          , HP.height_ "18"
          , SP.rx_ "3"
          ]
      , S.text_
          [ SP.x_ (number middle)
          , SP.y_ (number (bottom + 17))
          , HP.class_ "column moment"
          ]
          [text (date t)]
      ]
      where
        middle =
          max
            (left + momentWidth / 2)
            (min (right - momentWidth / 2) (across t))
    momentWidth = 96
    line name x1 y1 x2 y2 =
      S.line_
        [ HP.class_ name
        , SP.x1_ (number x1)
        , SP.y1_ (number y1)
        , SP.x2_ (number x2)
        , SP.y2_ (number y2)
        ]

    -- Invisible columns that catch the pointer.
    slots = 40 :: Int
    slotWidth = (right - left) / fromIntegral slots
    target n =
      S.path_
        [ HP.class_ "target"
        , SP.d_ $
            "M"
              <> number (left + fromIntegral n * slotWidth)
              <> " "
              <> number top
              <> "h"
              <> number slotWidth
              <> "v"
              <> number (bottom - top)
              <> "h-"
              <> number slotWidth
              <> "z"
        , HE.onPointerOver
            ( \_ ->
                PointAt . Just $
                  begins + (fromIntegral n + 0.5) / fromIntegral slots * windowYears
            )
        ]

number :: Double -> MisoString
number = fixed 1
