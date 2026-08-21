-- | Decoded aviation weather observations.
module AviationWeather.Metar
  ( FlightCategory(..)
  , Metar
  , MetarType(..)
  , Precipitation
  , TemperatureExtremes
  , metarCodec
  , metarsCodec
  , printFlightCategory
  , printMetarType
  ) where

import Prelude

import App.Codec (nullable, present, timestamp)
import AviationWeather.Cloud (CloudLayer, cloudsCodec)
import AviationWeather.Conditions (Visibility, Wind, visibilityCodec, windDirectionCodec)
import AviationWeather.Site (Site, fromSiteWire, icaoIdCodec, toSiteWire)
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Record as CAR
import Data.DateTime (DateTime)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Show.Generic (genericShow)
import Weather.Units (Celsius, Feet, Hectopascals, Inches, celsius, feet, hectopascals, inches, knots, meters, posixSeconds)

-- | How the observation was encoded. `METAR` is the routine hourly report and
-- | `SPECI` an unscheduled one issued when conditions change; the rest are
-- | marine and synoptic reports carried by the same endpoint.
data MetarType
  = Metar
  | Speci
  | Synop
  | Buoy
  | Cman

derive instance Eq MetarType
derive instance Ord MetarType
derive instance Generic MetarType _

instance Show MetarType where
  show = genericShow

printMetarType :: MetarType -> String
printMetarType = case _ of
  Metar -> "METAR"
  Speci -> "SPECI"
  Synop -> "SYNOP"
  Buoy -> "BUOY"
  Cman -> "CMAN"

parseMetarType :: String -> Maybe MetarType
parseMetarType = case _ of
  "METAR" -> Just Metar
  "SPECI" -> Just Speci
  "SYNOP" -> Just Synop
  "BUOY" -> Just Buoy
  "CMAN" -> Just Cman
  _ -> Nothing

-- | The ceiling-and-visibility band the observation falls in, worst-first:
-- | visual, marginal visual, instrument, low instrument.
data FlightCategory
  = VFR
  | MVFR
  | IFR
  | LIFR

derive instance Eq FlightCategory
derive instance Ord FlightCategory
derive instance Generic FlightCategory _

instance Show FlightCategory where
  show = genericShow

printFlightCategory :: FlightCategory -> String
printFlightCategory = case _ of
  VFR -> "VFR"
  MVFR -> "MVFR"
  IFR -> "IFR"
  LIFR -> "LIFR"

parseFlightCategory :: String -> Maybe FlightCategory
parseFlightCategory = case _ of
  "VFR" -> Just VFR
  "MVFR" -> Just MVFR
  "IFR" -> Just IFR
  "LIFR" -> Just LIFR
  _ -> Nothing

type Precipitation =
  { lastHour :: Maybe Inches
  , lastThreeHours :: Maybe Inches
  , lastSixHours :: Maybe Inches
  , lastDay :: Maybe Inches
  }

type TemperatureExtremes =
  { maxLastSixHours :: Maybe Celsius
  , minLastSixHours :: Maybe Celsius
  , maxLastDay :: Maybe Celsius
  , minLastDay :: Maybe Celsius
  }

type Metar =
  { site :: Site
  , observedAt :: DateTime
  , reportedAt :: Maybe DateTime
  , receivedAt :: Maybe DateTime
  , reportType :: MetarType
  , raw :: String
  , temperature :: Maybe Celsius
  , dewpoint :: Maybe Celsius
  , wind :: Wind
  , visibility :: Maybe Visibility
  , verticalVisibility :: Maybe Feet
  , clouds :: Array CloudLayer
  , presentWeather :: Maybe String
  , altimeter :: Maybe Hectopascals
  , seaLevelPressure :: Maybe Hectopascals
  , pressureTendency :: Maybe Hectopascals
  , temperatureExtremes :: TemperatureExtremes
  , precipitation :: Precipitation
  , snowDepth :: Maybe Inches
  , flightCategory :: Maybe FlightCategory
  }

-- | The endpoint answers with an array, and with an empty one for a station
-- | that has reported nothing in the window asked for.
metarsCodec :: JsonCodec (Array Metar)
metarsCodec = CA.array metarCodec

-- | Almost every field here is optional, and the observation carrying all of
-- | them does not exist: a station reports what its instruments measured. Note
-- | that absent fields are *omitted* from a METAR rather than sent as null,
-- | which is the opposite of what the TAF endpoint does — `nullable` accepts
-- | either.
metarCodec :: JsonCodec Metar
metarCodec = CA.prismaticCodec "Metar" fromWire toWire wireCodec
  where
  wireCodec = CAR.object "Metar"
    { icaoId: icaoIdCodec
    , lat: CA.number
    , lon: CA.number
    , elev: meters
    , name: CA.string
    , obsTime: posixSeconds
    , reportTime: nullable timestamp
    , receiptTime: nullable timestamp
    , metarType: metarTypeCodec
    , rawOb: CA.string
    , temp: nullable celsius
    , dewp: nullable celsius
    , wdir: nullable windDirectionCodec
    , wspd: nullable knots
    , wgst: nullable knots
    , visib: nullable visibilityCodec
    , vertVis: nullable feet
    , clouds: cloudsCodec
    , wxString: nullable CA.string
    , altim: nullable hectopascals
    , slp: nullable hectopascals
    , presTend: nullable hectopascals
    , maxT: nullable celsius
    , minT: nullable celsius
    , maxT24: nullable celsius
    , minT24: nullable celsius
    , precip: nullable inches
    , pcp3hr: nullable inches
    , pcp6hr: nullable inches
    , pcp24hr: nullable inches
    , snow: nullable inches
    , fltCat: nullable flightCategoryCodec
    }

  fromWire wire =
    { site: _
    , observedAt: wire.obsTime
    , reportedAt: present wire.reportTime
    , receivedAt: present wire.receiptTime
    , reportType: wire.metarType
    , raw: wire.rawOb
    , temperature: present wire.temp
    , dewpoint: present wire.dewp
    , wind:
        { direction: present wire.wdir
        , speed: present wire.wspd
        , gust: present wire.wgst
        }
    , visibility: present wire.visib
    , verticalVisibility: present wire.vertVis
    , clouds: fromMaybe [] (present wire.clouds)
    , presentWeather: present wire.wxString
    , altimeter: present wire.altim
    , seaLevelPressure: present wire.slp
    , pressureTendency: present wire.presTend
    , temperatureExtremes:
        { maxLastSixHours: present wire.maxT
        , minLastSixHours: present wire.minT
        , maxLastDay: present wire.maxT24
        , minLastDay: present wire.minT24
        }
    , precipitation:
        { lastHour: present wire.precip
        , lastThreeHours: present wire.pcp3hr
        , lastSixHours: present wire.pcp6hr
        , lastDay: present wire.pcp24hr
        }
    , snowDepth: present wire.snow
    , flightCategory: present wire.fltCat
    } <$> fromSiteWire wire

  toWire observation =
    { icaoId: site.icaoId
    , lat: site.lat
    , lon: site.lon
    , elev: site.elev
    , name: site.name
    , obsTime: observation.observedAt
    , reportTime: Just observation.reportedAt
    , receiptTime: Just observation.receivedAt
    , metarType: observation.reportType
    , rawOb: observation.raw
    , temp: Just observation.temperature
    , dewp: Just observation.dewpoint
    , wdir: Just observation.wind.direction
    , wspd: Just observation.wind.speed
    , wgst: Just observation.wind.gust
    , visib: Just observation.visibility
    , vertVis: Just observation.verticalVisibility
    , clouds: Just (Just observation.clouds)
    , wxString: Just observation.presentWeather
    , altim: Just observation.altimeter
    , slp: Just observation.seaLevelPressure
    , presTend: Just observation.pressureTendency
    , maxT: Just observation.temperatureExtremes.maxLastSixHours
    , minT: Just observation.temperatureExtremes.minLastSixHours
    , maxT24: Just observation.temperatureExtremes.maxLastDay
    , minT24: Just observation.temperatureExtremes.minLastDay
    , precip: Just observation.precipitation.lastHour
    , pcp3hr: Just observation.precipitation.lastThreeHours
    , pcp6hr: Just observation.precipitation.lastSixHours
    , pcp24hr: Just observation.precipitation.lastDay
    , snow: Just observation.snowDepth
    , fltCat: Just observation.flightCategory
    }
    where
    site = toSiteWire observation.site

metarTypeCodec :: JsonCodec MetarType
metarTypeCodec = CA.prismaticCodec "MetarType" parseMetarType printMetarType CA.string

flightCategoryCodec :: JsonCodec FlightCategory
flightCategoryCodec =
  CA.prismaticCodec "FlightCategory" parseFlightCategory printFlightCategory CA.string
