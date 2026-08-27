-- | A clock that does not run.
-- |
-- | `App.Log` stamps every message with whatever the environment's clock
-- | reports, so stopping it turns a timestamp from something a test can only
-- | observe into something it can assert. The hermetic suite reads no clock
-- | but this one.
module Test.Clock
  ( stopped
  , stoppedAt
  , stoppedInstant
  , stoppedInstantMillis
  ) where

import Prelude

import App.Clock (Clock(..))
import Data.Maybe (maybe)
import Effect.Exception (throw)
import Temporal.Instant as Instant

-- | A clock stopped at `stoppedInstant`, for the tests that need one but do
-- | not care what it reports.
stopped :: Clock
stopped = stoppedAt stoppedInstant

-- | A clock stopped at the instant named. Parsing is fallible and the argument
-- | is a literal, so a bad one fails the first time the clock is read rather
-- | than making every caller discharge a `Maybe`.
stoppedAt :: String -> Clock
stoppedAt raw = Clock
  { now: maybe (throw ("not an instant: " <> raw)) pure (Instant.fromString raw)
  }

-- | What `stopped` reports, and the milliseconds since the epoch that
-- | `Data.Log.Message` records for it.
stoppedInstant :: String
stoppedInstant = "2026-08-21T22:16:04.720Z"

stoppedInstantMillis :: Number
stoppedInstantMillis = 1787350564720.0
