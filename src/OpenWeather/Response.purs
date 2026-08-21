module OpenWeather.Response
  ( Condition
  , CurrentWeather
  , Measurements
  , Precipitation
  , Sun
  , Wind
  , currentWeatherCodec
  , primaryCondition
  ) where

import Prelude

import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Record as CAR
import Data.DateTime (DateTime)
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Seconds)
import Geo.Coordinates (Coordinates, lat, long, mkCoordinates)
import OpenWeather.Units (Kelvin, MetresPerSecond, kelvin, metresPerSecond, posixSeconds, secondsOffset)

type CurrentWeather =
  { coordinates :: Coordinates
  , conditions :: NonEmptyArray Condition
  , measurements :: Measurements
  , visibility :: Maybe Int
  , wind :: Wind
  , cloudiness :: Int
  , rain :: Maybe Precipitation
  , snow :: Maybe Precipitation
  , observedAt :: DateTime
  , sun :: Sun
  , timezoneOffset :: Seconds
  , cityId :: Int
  , cityName :: String
  }

type Condition =
  { id :: Int
  , main :: String
  , description :: String
  , icon :: String
  }

type Measurements =
  { temp :: Kelvin
  , feelsLike :: Kelvin
  , tempMin :: Maybe Kelvin
  , tempMax :: Maybe Kelvin
  , pressure :: Int
  , humidity :: Int
  , seaLevel :: Maybe Int
  , groundLevel :: Maybe Int
  }

type Wind =
  { speed :: MetresPerSecond
  , degrees :: Int
  , gust :: Maybe MetresPerSecond
  }

type Precipitation =
  { lastHour :: Maybe Number
  , lastThreeHours :: Maybe Number
  }

type Sun =
  { country :: Maybe String
  , sunrise :: DateTime
  , sunset :: DateTime
  }

-- | Total, because `conditions` is a `NonEmptyArray`.
primaryCondition :: CurrentWeather -> Condition
primaryCondition = NonEmptyArray.head <<< _.conditions

currentWeatherCodec :: JsonCodec CurrentWeather
currentWeatherCodec =
  CA.prismaticCodec "CurrentWeather" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "CurrentWeather"
    { coord: coordinatesCodec
    , weather: nonEmptyArray conditionCodec
    , main: measurementsCodec
    , visibility: CAR.optional CA.int
    , wind: windCodec
    , clouds: cloudinessCodec
    , rain: CAR.optional precipitationCodec
    , snow: CAR.optional precipitationCodec
    , dt: posixSeconds
    , sys: sunCodec
    , timezone: secondsOffset
    , id: CA.int
    , name: CA.string
    }

  fromWire wire =
    { coordinates: wire.coord
    , conditions: wire.weather
    , measurements: wire.main
    , visibility: wire.visibility
    , wind: wire.wind
    , cloudiness: wire.clouds
    , rain: wire.rain
    , snow: wire.snow
    , observedAt: wire.dt
    , sun: wire.sys
    , timezoneOffset: wire.timezone
    , cityId: wire.id
    , cityName: wire.name
    }

  toWire current =
    { coord: current.coordinates
    , weather: current.conditions
    , main: current.measurements
    , visibility: current.visibility
    , wind: current.wind
    , clouds: current.cloudiness
    , rain: current.rain
    , snow: current.snow
    , dt: current.observedAt
    , sys: current.sun
    , timezone: current.timezoneOffset
    , id: current.cityId
    , name: current.cityName
    }

-- | Reuses `mkCoordinates`, so an out-of-range pair from the API is a decode
-- | error rather than a bad `Coordinates`. Note the wire key is `lon`.
coordinatesCodec :: JsonCodec Coordinates
coordinatesCodec = CA.prismaticCodec "Coordinates" mkCoordinates' toWire wireCodec
  where
  wireCodec = CAR.object "Coordinates" { lat: CA.number, lon: CA.number }
  mkCoordinates' wire = mkCoordinates { lat: wire.lat, long: wire.lon }
  toWire coordinates = { lat: lat coordinates, lon: long coordinates }

conditionCodec :: JsonCodec Condition
conditionCodec = CAR.object "Condition"
  { id: CA.int
  , main: CA.string
  , description: CA.string
  , icon: CA.string
  }

measurementsCodec :: JsonCodec Measurements
measurementsCodec =
  CA.prismaticCodec "Measurements" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "Measurements"
    { temp: kelvin
    , feels_like: kelvin
    , temp_min: CAR.optional kelvin
    , temp_max: CAR.optional kelvin
    , pressure: CA.int
    , humidity: CA.int
    , sea_level: CAR.optional CA.int
    , grnd_level: CAR.optional CA.int
    }

  fromWire wire =
    { temp: wire.temp
    , feelsLike: wire.feels_like
    , tempMin: wire.temp_min
    , tempMax: wire.temp_max
    , pressure: wire.pressure
    , humidity: wire.humidity
    , seaLevel: wire.sea_level
    , groundLevel: wire.grnd_level
    }

  toWire measurements =
    { temp: measurements.temp
    , feels_like: measurements.feelsLike
    , temp_min: measurements.tempMin
    , temp_max: measurements.tempMax
    , pressure: measurements.pressure
    , humidity: measurements.humidity
    , sea_level: measurements.seaLevel
    , grnd_level: measurements.groundLevel
    }

windCodec :: JsonCodec Wind
windCodec = CA.prismaticCodec "Wind" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "Wind"
    { speed: metresPerSecond
    , deg: CA.int
    , gust: CAR.optional metresPerSecond
    }

  fromWire wire = { speed: wire.speed, degrees: wire.deg, gust: wire.gust }
  toWire wind = { speed: wind.speed, deg: wind.degrees, gust: wind.gust }

sunCodec :: JsonCodec Sun
sunCodec = CA.prismaticCodec "Sun" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "Sun"
    { country: CAR.optional CA.string
    , sunrise: posixSeconds
    , sunset: posixSeconds
    }

  fromWire wire = wire
  toWire sun = sun

-- | `clouds` is a one-field object; the domain type keeps just the percentage.
cloudinessCodec :: JsonCodec Int
cloudinessCodec = CA.prismaticCodec "Cloudiness" (Just <<< _.all) { all: _ } wireCodec
  where
  wireCodec = CAR.object "Cloudiness" { all: CA.int }

-- | Precipitation volumes are keyed `"1h"` / `"3h"`, neither of which is a
-- | usable PureScript label without quoting.
precipitationCodec :: JsonCodec Precipitation
precipitationCodec =
  CA.prismaticCodec "Precipitation" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "Precipitation"
    { "1h": CAR.optional CA.number
    , "3h": CAR.optional CA.number
    }

  fromWire wire = { lastHour: wire."1h", lastThreeHours: wire."3h" }
  toWire volume = { "1h": volume.lastHour, "3h": volume.lastThreeHours }

-- | The API types `weather` as an array, but an observation always carries at
-- | least one condition. Encoding this here keeps `primaryCondition` total.
nonEmptyArray :: forall a. JsonCodec a -> JsonCodec (NonEmptyArray a)
nonEmptyArray inner =
  CA.prismaticCodec "NonEmptyArray"
    NonEmptyArray.fromArray
    NonEmptyArray.toArray
    (CA.array inner)
