module OpenWeather.Units
  ( Celsius(..)
  , Fahrenheit(..)
  , Feet(..)
  , Kelvin(..)
  , Meters(..)
  , MetersPerSecond(..)
  , celsius
  , display
  , fahrenheit
  , feet
  , fromCelsius
  , fromFahrenheit
  , fromFeet
  , kelvin
  , metersPerSecond
  , posixSeconds
  , secondsOffset
  , toCelsius
  , toFahrenheit
  ) where

import Prelude

import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.DateTime (DateTime)
import Data.DateTime.Instant (fromDateTime, instant, toDateTime, unInstant)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Number as Number
import Data.Time.Duration (Milliseconds(..), Seconds(..))

-- | OpenWeather reports temperature in Kelvin unless `units` is passed on the
-- | request. Wrapping it stops a Kelvin reading being rendered as °C or °F.
newtype Kelvin = Kelvin Number

derive instance Newtype Kelvin _
derive newtype instance Eq Kelvin
derive newtype instance Ord Kelvin

instance Show Kelvin where
  show (Kelvin degrees) = show degrees <> "K"

-- | A temperature that has already been shifted out of Kelvin. Distinct from
-- | `Fahrenheit` so a scale conversion cannot be silently skipped or applied
-- | twice.
newtype Celsius = Celsius Number

derive instance Newtype Celsius _
derive newtype instance Eq Celsius
derive newtype instance Ord Celsius

instance Show Celsius where
  show (Celsius degrees) = show degrees <> "°C"

newtype Fahrenheit = Fahrenheit Number

derive instance Newtype Fahrenheit _
derive newtype instance Eq Fahrenheit
derive newtype instance Ord Fahrenheit

instance Show Fahrenheit where
  show (Fahrenheit degrees) = show degrees <> "°F"

-- | One decimal place, as a scale factor to round through.
displayScale :: Number
displayScale = 10.0

-- | A reading carries more decimals than it means: OpenWeather reports two at
-- | best, and shifting between scales leaves binary dust well below that
-- | ("28.180000000000007°C"). This rounds for output, borrowing the unit from
-- | the value's own `Show`, which stays faithful to what was decoded.
display :: ∀ a. Newtype a Number => Show a => a -> String
display reading = show (wrap (rounded (unwrap reading)) :: a)
  where
  -- | The `+ 0.0` is what keeps a small negative from printing as "-0.0".
  rounded value = Number.round (value * displayScale) / displayScale + 0.0

-- | Kelvin and Celsius share a degree size, so the conversion is a shift by
-- | absolute zero.
absoluteZero :: Number
absoluteZero = 273.15

celsius :: Kelvin -> Celsius
celsius (Kelvin degrees) = Celsius (degrees - absoluteZero)

fromCelsius :: Celsius -> Kelvin
fromCelsius (Celsius degrees) = Kelvin (degrees + absoluteZero)

toFahrenheit :: Celsius -> Fahrenheit
toFahrenheit (Celsius degrees) = Fahrenheit (degrees * 1.8 + 32.0)

toCelsius :: Fahrenheit -> Celsius
toCelsius (Fahrenheit degrees) = Celsius ((degrees - 32.0) / 1.8)

fahrenheit :: Kelvin -> Fahrenheit
fahrenheit = toFahrenheit <<< celsius

fromFahrenheit :: Fahrenheit -> Kelvin
fromFahrenheit = fromCelsius <<< toCelsius

kelvin :: JsonCodec Kelvin
kelvin = CA.coercible "Kelvin" CA.number

newtype MetersPerSecond = MetersPerSecond Number

derive instance Newtype MetersPerSecond _
derive newtype instance Eq MetersPerSecond
derive newtype instance Ord MetersPerSecond
derive newtype instance Show MetersPerSecond

metersPerSecond :: JsonCodec MetersPerSecond
metersPerSecond = CA.coercible "MetersPerSecond" CA.number

-- | Lengths OpenWeather reports — `visibility`, for one — are metric whatever
-- | the `units` parameter says, so the wire unit and the display unit are
-- | separate types.
newtype Meters = Meters Number

derive instance Newtype Meters _
derive newtype instance Eq Meters
derive newtype instance Ord Meters

instance Show Meters where
  show (Meters length) = show length <> "m"

newtype Feet = Feet Number

derive instance Newtype Feet _
derive newtype instance Eq Feet
derive newtype instance Ord Feet

instance Show Feet where
  show (Feet length) = show length <> "ft"

-- | A foot is defined as exactly 0.3048 metres, so neither direction loses
-- | anything beyond the usual binary rounding.
metersPerFoot :: Number
metersPerFoot = 0.3048

feet :: Meters -> Feet
feet (Meters length) = Feet (length / metersPerFoot)

fromFeet :: Feet -> Meters
fromFeet (Feet length) = Meters (length * metersPerFoot)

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
