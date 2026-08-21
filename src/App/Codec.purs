-- | Codec helpers that are not specific to any one API.
module App.Codec
  ( nullable
  , present
  , timestamp
  ) where

import Prelude

import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Compat as CAC
import Data.Codec.Argonaut.Record as CAR
import Data.DateTime (DateTime)
import Data.Either (hush)
import Data.Formatter.DateTime (FormatterCommand(..), format, unformat)
import Data.List (List, (:))
import Data.List as List
import Data.Maybe (Maybe)
import Data.String as String

-- | A field that may be absent *or* present and explicitly `null`.
-- |
-- | `CAR.optional` alone covers only the first: it reads a missing key as
-- | `Nothing`, but hands an explicit `null` to the inner codec, which rejects
-- | it. The two are not interchangeable in practice — AviationWeather omits
-- | absent METAR fields entirely and nulls absent TAF ones — so a codec that
-- | handles only one of them will decode one endpoint and fail the other.
-- |
-- | The field lands in the wire record as `Maybe (Maybe a)`: the outer for
-- | absence, the inner for null. Collapse it with `present`.
nullable :: ∀ a. JsonCodec a -> CAR.Optional (Maybe a)
nullable = CAR.optional <<< CAC.maybe

-- | Collapses `nullable`'s two ways of saying "no value" into one.
-- |
-- | Encoding is therefore lossy in one direction: a field that was missing and
-- | a field that was null both go back out as an explicit null. Nothing
-- | downstream distinguishes them, and the API's own choice between the two is
-- | not consistent enough to preserve — but it does mean a re-encoded METAR
-- | carries keys the original omitted.
present :: ∀ a. Maybe (Maybe a) -> Maybe a
present = join

-- | An instant written as text rather than as a count of seconds.
-- |
-- | AviationWeather sends `2026-08-21T22:16:04.720Z`, though its OpenAPI
-- | document describes the same fields as `yyyy-mm-dd hh:mm:ss.sssZ`. Both are
-- | accepted: the separator is normalised before parsing, so whichever the API
-- | is actually sending on the day, the codec reads it.
timestamp :: JsonCodec DateTime
timestamp = CA.prismaticCodec "Timestamp" parse render CA.string
  where
  parse = hush <<< unformat isoFormat <<< normalise

  render = format isoFormat

  -- | The date and the time are separated by `T`, not a space.
  normalise = String.replaceAll (String.Pattern " ") (String.Replacement "T")

isoFormat :: List FormatterCommand
isoFormat =
  YearFull
    : Placeholder "-"
    : MonthTwoDigits
    : Placeholder "-"
    : DayOfMonthTwoDigits
    : Placeholder "T"
    : Hours24
    : Placeholder ":"
    : MinutesTwoDigits
    : Placeholder ":"
    : SecondsTwoDigits
    : Placeholder "."
    : Milliseconds
    : Placeholder "Z"
    : List.Nil
