-- | The units the weather APIs report in, and the conversions between them.
-- |
-- | Every reading is a newtype rather than a bare `Number`, so a value cannot
-- | be rendered in a scale it was never converted to. Conversions are named for
-- | both ends — `kelvinToCelsius` rather than `celsius` — because more than one
-- | scale converts to Celsius, and because it leaves the bare names free for
-- | the codecs.
module Weather.Units
  ( Celsius(..)
  , Fahrenheit(..)
  , Feet(..)
  , Hectopascals(..)
  , Inches(..)
  , InchesOfMercury(..)
  , Kelvin(..)
  , Knots(..)
  , Meters(..)
  , MetersPerSecond(..)
  , StatuteMiles(..)
  , celsius
  , celsiusToFahrenheit
  , celsiusToKelvin
  , display
  , fahrenheitToCelsius
  , fahrenheitToKelvin
  , feet
  , feetToMeters
  , hectopascals
  , hectopascalsToInchesOfMercury
  , inches
  , inchesOfMercuryToHectopascals
  , kelvin
  , kelvinToCelsius
  , kelvinToFahrenheit
  , knots
  , knotsToMetersPerSecond
  , meters
  , metersPerSecond
  , metersPerSecondToKnots
  , metersToFeet
  , metersToStatuteMiles
  , posixSeconds
  , secondsOffset
  , statuteMiles
  , statuteMilesToMeters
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

-- | A reading carries more decimals than it means: the APIs report two at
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

kelvinToCelsius :: Kelvin -> Celsius
kelvinToCelsius (Kelvin degrees) = Celsius (degrees - absoluteZero)

celsiusToKelvin :: Celsius -> Kelvin
celsiusToKelvin (Celsius degrees) = Kelvin (degrees + absoluteZero)

celsiusToFahrenheit :: Celsius -> Fahrenheit
celsiusToFahrenheit (Celsius degrees) = Fahrenheit (degrees * 1.8 + 32.0)

fahrenheitToCelsius :: Fahrenheit -> Celsius
fahrenheitToCelsius (Fahrenheit degrees) = Celsius ((degrees - 32.0) / 1.8)

kelvinToFahrenheit :: Kelvin -> Fahrenheit
kelvinToFahrenheit = celsiusToFahrenheit <<< kelvinToCelsius

fahrenheitToKelvin :: Fahrenheit -> Kelvin
fahrenheitToKelvin = celsiusToKelvin <<< fahrenheitToCelsius

kelvin :: JsonCodec Kelvin
kelvin = CA.coercible "Kelvin" CA.number

-- | AviationWeather reports temperatures in Celsius directly.
celsius :: JsonCodec Celsius
celsius = CA.coercible "Celsius" CA.number

newtype MetersPerSecond = MetersPerSecond Number

derive instance Newtype MetersPerSecond _
derive newtype instance Eq MetersPerSecond
derive newtype instance Ord MetersPerSecond
derive newtype instance Show MetersPerSecond

metersPerSecond :: JsonCodec MetersPerSecond
metersPerSecond = CA.coercible "MetersPerSecond" CA.number

-- | Aviation reports wind in knots, and nothing else does.
newtype Knots = Knots Number

derive instance Newtype Knots _
derive newtype instance Eq Knots
derive newtype instance Ord Knots

instance Show Knots where
  show (Knots speed) = show speed <> "kt"

knots :: JsonCodec Knots
knots = CA.coercible "Knots" CA.number

-- | A knot is one nautical mile per hour, and a nautical mile is defined as
-- | exactly 1852 meters.
metersPerSecondPerKnot :: Number
metersPerSecondPerKnot = 1852.0 / 3600.0

knotsToMetersPerSecond :: Knots -> MetersPerSecond
knotsToMetersPerSecond (Knots speed) =
  MetersPerSecond (speed * metersPerSecondPerKnot)

metersPerSecondToKnots :: MetersPerSecond -> Knots
metersPerSecondToKnots (MetersPerSecond speed) =
  Knots (speed / metersPerSecondPerKnot)

-- | Lengths OpenWeather reports — `visibility`, for one — are metric whatever
-- | the `units` parameter says, so the wire unit and the display unit are
-- | separate types.
newtype Meters = Meters Number

derive instance Newtype Meters _
derive newtype instance Eq Meters
derive newtype instance Ord Meters

instance Show Meters where
  show (Meters length) = show length <> "m"

meters :: JsonCodec Meters
meters = CA.coercible "Meters" CA.number

newtype Feet = Feet Number

derive instance Newtype Feet _
derive newtype instance Eq Feet
derive newtype instance Ord Feet

instance Show Feet where
  show (Feet length) = show length <> "ft"

feet :: JsonCodec Feet
feet = CA.coercible "Feet" CA.number

-- | A foot is defined as exactly 0.3048 meters, so neither direction loses
-- | anything beyond the usual binary rounding.
metersPerFoot :: Number
metersPerFoot = 0.3048

metersToFeet :: Meters -> Feet
metersToFeet (Meters length) = Feet (length / metersPerFoot)

feetToMeters :: Feet -> Meters
feetToMeters (Feet length) = Meters (length * metersPerFoot)

-- | Aviation visibility is in statute miles, not the nautical miles the rest
-- | of aviation measures distance in.
newtype StatuteMiles = StatuteMiles Number

derive instance Newtype StatuteMiles _
derive newtype instance Eq StatuteMiles
derive newtype instance Ord StatuteMiles

instance Show StatuteMiles where
  show (StatuteMiles length) = show length <> "sm"

statuteMiles :: JsonCodec StatuteMiles
statuteMiles = CA.coercible "StatuteMiles" CA.number

-- | A statute mile is defined as exactly 1609.344 meters.
metersPerStatuteMile :: Number
metersPerStatuteMile = 1609.344

statuteMilesToMeters :: StatuteMiles -> Meters
statuteMilesToMeters (StatuteMiles length) =
  Meters (length * metersPerStatuteMile)

metersToStatuteMiles :: Meters -> StatuteMiles
metersToStatuteMiles (Meters length) =
  StatuteMiles (length / metersPerStatuteMile)

-- | Pressure as the API reports it. Note that AviationWeather converts the
-- | altimeter setting to hectopascals even though the raw METAR it decoded
-- | carries inches of mercury, so a US altimeter setting arrives here as
-- | 1016.7 rather than 30.02.
newtype Hectopascals = Hectopascals Number

derive instance Newtype Hectopascals _
derive newtype instance Eq Hectopascals
derive newtype instance Ord Hectopascals

instance Show Hectopascals where
  show (Hectopascals pressure) = show pressure <> "hPa"

hectopascals :: JsonCodec Hectopascals
hectopascals = CA.coercible "Hectopascals" CA.number

-- | Precipitation and snow depth, which aviation reports in inches whatever
-- | the rest of the report is measured in.
newtype Inches = Inches Number

derive instance Newtype Inches _
derive newtype instance Eq Inches
derive newtype instance Ord Inches

instance Show Inches where
  show (Inches length) = show length <> "in"

inches :: JsonCodec Inches
inches = CA.coercible "Inches" CA.number

newtype InchesOfMercury = InchesOfMercury Number

derive instance Newtype InchesOfMercury _
derive newtype instance Eq InchesOfMercury
derive newtype instance Ord InchesOfMercury

instance Show InchesOfMercury where
  show (InchesOfMercury pressure) = show pressure <> "inHg"

-- | An inch of mercury is 3386.388640341 pascals by definition.
hectopascalsPerInchOfMercury :: Number
hectopascalsPerInchOfMercury = 33.86388640341

inchesOfMercuryToHectopascals :: InchesOfMercury -> Hectopascals
inchesOfMercuryToHectopascals (InchesOfMercury pressure) =
  Hectopascals (pressure * hectopascalsPerInchOfMercury)

hectopascalsToInchesOfMercury :: Hectopascals -> InchesOfMercury
hectopascalsToInchesOfMercury (Hectopascals pressure) =
  InchesOfMercury (pressure / hectopascalsPerInchOfMercury)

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
