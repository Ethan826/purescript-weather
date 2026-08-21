module OpenWeather.Units
  ( Kelvin(..)
  , MetresPerSecond(..)
  , celsius
  , kelvin
  , metresPerSecond
  , posixSeconds
  , secondsOffset
  ) where

import Prelude

import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.DateTime (DateTime)
import Data.DateTime.Instant (fromDateTime, instant, toDateTime, unInstant)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap)
import Data.Time.Duration (Milliseconds(..), Seconds(..))

-- | OpenWeather reports temperature in Kelvin unless `units` is passed on the
-- | request. Wrapping it stops a Kelvin reading being rendered as °C or °F.
newtype Kelvin = Kelvin Number

derive instance Newtype Kelvin _
derive newtype instance Eq Kelvin
derive newtype instance Ord Kelvin

instance Show Kelvin where
  show (Kelvin degrees) = show degrees <> "K"

celsius :: Kelvin -> Number
celsius (Kelvin degrees) = degrees - 273.15

kelvin :: JsonCodec Kelvin
kelvin = CA.coercible "Kelvin" CA.number

newtype MetresPerSecond = MetresPerSecond Number

derive instance Newtype MetresPerSecond _
derive newtype instance Eq MetresPerSecond
derive newtype instance Ord MetresPerSecond
derive newtype instance Show MetresPerSecond

metresPerSecond :: JsonCodec MetresPerSecond
metresPerSecond = CA.coercible "MetresPerSecond" CA.number

-- | `dt`, `sunrise` and `sunset` are Unix timestamps in *seconds*, not the
-- | milliseconds JavaScript uses.
posixSeconds :: JsonCodec DateTime
posixSeconds = CA.prismaticCodec "PosixSeconds" toDateTime' fromDateTime' CA.int
  where
  toDateTime' seconds =
    toDateTime <$> instant (Milliseconds (Int.toNumber seconds * 1000.0))

  fromDateTime' =
    Int.round <<< (_ / 1000.0) <<< unwrap <<< unInstant <<< fromDateTime

-- | `timezone` is a shift from UTC in seconds, which may be negative.
secondsOffset :: JsonCodec Seconds
secondsOffset = CA.prismaticCodec "SecondsOffset" toSeconds fromSeconds CA.int
  where
  toSeconds = Just <<< Seconds <<< Int.toNumber
  fromSeconds = Int.round <<< unwrap
