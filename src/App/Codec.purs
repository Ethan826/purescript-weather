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
import Data.Maybe (Maybe)
import Temporal.Instant (Instant)
import Temporal.Instant as Instant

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
-- | document describes the same fields as `yyyy-mm-dd hh:mm:ss.sssZ`. ISO 8601
-- | permits either separator and Temporal reads both, so nothing has to be
-- | normalized before parsing and a time falling on a whole second is read
-- | rather than rejected for carrying no fraction.
-- |
-- | Encoding drops trailing zeros from the fraction, so a re-encoded timestamp
-- | is the same instant but not the same characters. Nothing here sends one:
-- | `HttpClient` only gets.
timestamp :: JsonCodec Instant
timestamp =
  CA.prismaticCodec "Timestamp" Instant.fromString Instant.toString CA.string
