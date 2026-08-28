module App.Clock
  ( Clock(..)
  , Time
  , systemClock
  ) where

import Effect (Effect)
import Temporal.Instant (Instant)
import Temporal.Now (instant)

newtype Clock = Clock { now :: Effect Instant }

type Time r = (clock :: Clock | r)

systemClock :: Clock
systemClock = Clock { now: instant }
