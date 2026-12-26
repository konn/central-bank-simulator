{- | Line charts of the published statistics over the last ten years.

All charts share one crosshair: pointing at a year in one of them shows the
values of that moment in the legends of all.
-}
module CentralBank.Web.View.Chart
  ( Chart (..)
  , Series (..)
  , chart
  , windowYears
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Miso (View, text)
import Miso.Html.Element qualified as H
import Miso.Html.Event qualified as HE
import Miso.Html.Property qualified as HP
import Miso.String (MisoString, ms)
import Miso.String qualified as MS
import Miso.Svg.Element qualified as S
import Miso.Svg.Property qualified as SP

import CentralBank.Economy (stepsPerYear)
import CentralBank.Report (Report (..))
import CentralBank.Web.Model (Message (..))
import CentralBank.Web.View.Axis (gridLines)
import CentralBank.Web.View.Glossary (Term, term)
import CentralBank.Web.View.Words (date, fixed)

data Chart = Chart
  { title :: !MisoString
  , series :: ![Series]
  , reference :: !(Maybe (Double, MisoString))
    -- ^ A level worth comparing with, and what it is.
  , atLeast :: !(Double, Double)
    -- ^ The vertical axis always covers this interval.
  }

-- | Values are in per cent.
data Series = Series
  { subject :: !Term
  , value :: !(Report -> Double)
  , delay :: !Int
    -- ^ Time steps until a value is published. Nothing is drawn before that.
  }

windowYears :: Double
windowYears = 10

-- The coordinate system of the drawing.
width, height, left, right, top, bottom :: Double
width = 480
height = 190
left = 40
right = 470
top = 8
bottom = 166

-- | Draw reports, newest first. The second argument is the time pointed at.
chart
  :: NonEmpty Report
  -> Maybe Double
  -> Chart
  -> View context props model Message
chart reports pointedAt c =
  H.figure_
    [HP.class_ "chart"]
    [ H.figcaption_
        []
        [ H.h3_ [] [text c.title, H.small_ [] [text ("%" <> maybe "" (const (" ・ " <> date shown.time)) pointedAt)]]
        , H.ul_
            [HP.class_ "legend"]
            [ H.li_
                []
                [ H.span_ [HP.class_ ("key s" <> ms n)] []
                , term s.subject
                , H.b_ [] [text (fixed 1 (s.value shown))]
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
                   , SP.cx_ (number (across marked.time))
                   , SP.cy_ (number (up (s.value marked)))
                   , SP.r_ "4"
                   ]
               | (n, s) <- numbered
               , let marked = latest shown.time s
               ]
            <> [ line "crosshair" (across shown.time) top (across shown.time) bottom
               | Just _ <- [pointedAt]
               ]
            <> map target [0 .. slots - 1]
        )
    ]
  where
    numbered = zip [1 :: Int ..] c.series
    now = (NonEmpty.head reports).time
    begins = max (NonEmpty.last reports).time (now - windowYears)
    visible = NonEmpty.takeWhile ((>= begins) . (.time)) reports
    shown = case pointedAt of
      Nothing -> NonEmpty.head reports
      Just t -> case dropWhile ((> t) . (.time)) visible of
        x : _ -> x
        [] -> NonEmpty.head reports

    published s =
      [ x
      | x <- visible
      , x.time <= now - fromIntegral s.delay / fromIntegral stepsPerYear + 1e-9
      ]
    latest t s = case dropWhile ((> t) . (.time)) (published s) of
      x : _ -> x
      [] -> shown

    -- Scales.
    values = [s.value x | s <- c.series, x <- visible]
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
          [ number (across x.time) <> " " <> number (up (s.value x))
          | x <- published s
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
      [ y
      | y <-
          [ -2
          , 0
            .. 2 * fromIntegral (floor ((begins + windowYears) / 2) :: Int)
          ]
      , y >= begins
      ]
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
