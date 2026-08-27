-- | Decoded Terminal Aerodrome Forecasts.
-- |
-- | A TAF is a sequence of forecast periods rather than a single set of
-- | conditions, so the payload nests where a METAR is flat.
module AviationWeather.Taf
  ( ChangeType
  , Extreme(..)
  , Forecast
  , Impact
  , ImpactVariable(..)
  , SurfaceTemperature
  , Taf
  , WindShear
  , nonBlank
  , printChangeType
  , printExtreme
  , printImpactVariable
  , tafCodec
  , tafsCodec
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
import Data.Filterable (maybeBool)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Show.Generic (genericShow)
import Data.String as String
import Weather.Units (Celsius, Feet, Hectopascals, Knots, celsius, feet, hectopascals, knots, meters, posixSeconds)

-- | Why a period differs from the one before it: a permanent change from a
-- | time (`FM`), a temporary fluctuation (`TEMPO`), a gradual transition
-- | (`BECMG`), or a probability group (`PROB`).
data ChangeType
  = FromTime
  | Temporary
  | Becoming
  | Probable

derive instance Eq ChangeType
derive instance Ord ChangeType

-- | Written out rather than derived through `Generic`: the constructors are
-- | not exported, and a `Generic` instance hands them straight back. The
-- | rendered name is what a caller can observe, so it is what `show` says.
instance Show ChangeType where
  show = printChangeType

printChangeType :: ChangeType -> String
printChangeType = case _ of
  FromTime -> "FM"
  Temporary -> "TEMPO"
  Becoming -> "BECMG"
  Probable -> "PROB"

parseChangeType :: String -> Maybe ChangeType
parseChangeType = case _ of
  "FM" -> Just FromTime
  "TEMPO" -> Just Temporary
  "BECMG" -> Just Becoming
  "PROB" -> Just Probable
  _ -> Nothing

-- | Icing or turbulence. The API spells the field `impactVar`, though its
-- | OpenAPI document calls it `var`.
data ImpactVariable
  = Icing
  | Turbulence

derive instance Eq ImpactVariable
derive instance Ord ImpactVariable
derive instance Generic ImpactVariable _

instance Show ImpactVariable where
  show = genericShow

printImpactVariable :: ImpactVariable -> String
printImpactVariable = case _ of
  Icing -> "ICE"
  Turbulence -> "TURB"

parseImpactVariable :: String -> Maybe ImpactVariable
parseImpactVariable = case _ of
  "ICE" -> Just Icing
  "TURB" -> Just Turbulence
  _ -> Nothing

data Extreme
  = Maximum
  | Minimum

derive instance Eq Extreme
derive instance Ord Extreme
derive instance Generic Extreme _

instance Show Extreme where
  show = genericShow

printExtreme :: Extreme -> String
printExtreme = case _ of
  Maximum -> "MAX"
  Minimum -> "MIN"

parseExtreme :: String -> Maybe Extreme
parseExtreme = case _ of
  "MAX" -> Just Maximum
  "MIN" -> Just Minimum
  _ -> Nothing

-- | A forecast layer of icing or turbulence. `minAlt` and `maxAlt` are
-- | documented as required but arrive null when the group names no altitudes.
type Impact =
  { variable :: ImpactVariable
  , intensity :: Int
  , minAltitude :: Maybe Feet
  , maxAltitude :: Maybe Feet
  }

type SurfaceTemperature =
  { validAt :: DateTime
  , temperature :: Celsius
  , extreme :: Extreme
  }

type WindShear =
  { height :: Maybe Feet
  , direction :: Maybe Int
  , speed :: Maybe Knots
  }

type Forecast =
  { from :: DateTime
  , to :: DateTime
  , becomingBy :: Maybe DateTime
  , change :: Maybe ChangeType
  , probability :: Maybe Int
  , wind :: Wind
  , windShear :: WindShear
  , visibility :: Maybe Visibility
  , verticalVisibility :: Maybe Feet
  , clouds :: Array CloudLayer
  , presentWeather :: Maybe String
  , notDecoded :: Maybe String
  , altimeter :: Maybe Hectopascals
  , impacts :: Array Impact
  , temperatures :: Array SurfaceTemperature
  }

type Taf =
  { site :: Site
  , issuedAt :: DateTime
  , bulletinAt :: Maybe DateTime
  , receivedAt :: Maybe DateTime
  , validFrom :: DateTime
  , validTo :: DateTime
  , raw :: String
  , mostRecent :: Boolean
  , remarks :: Maybe String
  , priority :: Int
  , forecasts :: Array Forecast
  }

tafsCodec :: JsonCodec (Array Taf)
tafsCodec = CA.array tafCodec

tafCodec :: JsonCodec Taf
tafCodec = CA.prismaticCodec "Taf" fromWire toWire wireCodec
  where
  wireCodec = CAR.object "Taf"
    { icaoId: icaoIdCodec
    , lat: CA.number
    , lon: CA.number
    , elev: meters
    , name: CA.string
    , issueTime: timestamp
    , bulletinTime: nullable timestamp
    , dbPopTime: nullable timestamp
    , validTimeFrom: posixSeconds
    , validTimeTo: posixSeconds
    , rawTAF: CA.string
    , mostRecent: flagCodec
    , remarks: nullable CA.string
    , prior: CA.int
    , fcsts: CA.array forecastCodec
    }

  fromWire wire =
    { site: _
    , issuedAt: wire.issueTime
    , bulletinAt: present wire.bulletinTime
    , receivedAt: present wire.dbPopTime
    , validFrom: wire.validTimeFrom
    , validTo: wire.validTimeTo
    , raw: wire.rawTAF
    , mostRecent: wire.mostRecent
    , remarks: present wire.remarks >>= nonBlank
    , priority: wire.prior
    , forecasts: wire.fcsts
    } <$> fromSiteWire wire

  toWire forecast =
    { icaoId: site.icaoId
    , lat: site.lat
    , lon: site.lon
    , elev: site.elev
    , name: site.name
    , issueTime: forecast.issuedAt
    , bulletinTime: Just forecast.bulletinAt
    , dbPopTime: Just forecast.receivedAt
    , validTimeFrom: forecast.validFrom
    , validTimeTo: forecast.validTo
    , rawTAF: forecast.raw
    , mostRecent: forecast.mostRecent
    , remarks: Just forecast.remarks
    , prior: forecast.priority
    , fcsts: forecast.forecasts
    }
    where
    site = toSiteWire forecast.site

forecastCodec :: JsonCodec Forecast
forecastCodec = CA.prismaticCodec "Forecast" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "Forecast"
    { timeFrom: posixSeconds
    , timeTo: posixSeconds
    , timeBec: nullable posixSeconds
    , fcstChange: nullable changeTypeCodec
    , probability: nullable CA.int
    , wdir: nullable windDirectionCodec
    , wspd: nullable knots
    , wgst: nullable knots
    , wshearHgt: nullable feet
    , wshearDir: nullable CA.int
    , wshearSpd: nullable knots
    , visib: nullable visibilityCodec
    , altim: nullable hectopascals
    , vertVis: nullable feet
    , wxString: nullable CA.string
    , notDecoded: nullable CA.string
    , clouds: cloudsCodec
    , icgTurb: CA.array impactCodec
    , temp: CA.array surfaceTemperatureCodec
    }

  fromWire wire =
    { from: wire.timeFrom
    , to: wire.timeTo
    , becomingBy: present wire.timeBec
    , change: present wire.fcstChange
    , probability: present wire.probability
    , wind:
        { direction: present wire.wdir
        , speed: present wire.wspd
        , gust: present wire.wgst
        }
    , windShear:
        { height: present wire.wshearHgt
        , direction: present wire.wshearDir
        , speed: present wire.wshearSpd
        }
    , visibility: present wire.visib
    , verticalVisibility: present wire.vertVis
    , clouds: fromMaybe [] (present wire.clouds)
    , presentWeather: present wire.wxString
    , notDecoded: present wire.notDecoded
    , altimeter: present wire.altim
    , impacts: wire.icgTurb
    , temperatures: wire.temp
    }

  toWire period =
    { timeFrom: period.from
    , timeTo: period.to
    , timeBec: Just period.becomingBy
    , fcstChange: Just period.change
    , probability: Just period.probability
    , wdir: Just period.wind.direction
    , wspd: Just period.wind.speed
    , wgst: Just period.wind.gust
    , wshearHgt: Just period.windShear.height
    , wshearDir: Just period.windShear.direction
    , wshearSpd: Just period.windShear.speed
    , visib: Just period.visibility
    , altim: Just period.altimeter
    , vertVis: Just period.verticalVisibility
    , wxString: Just period.presentWeather
    , notDecoded: Just period.notDecoded
    , clouds: Just (Just period.clouds)
    , icgTurb: period.impacts
    , temp: period.temperatures
    }

impactCodec :: JsonCodec Impact
impactCodec = CA.prismaticCodec "Impact" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "Impact"
    { impactVar: impactVariableCodec
    , intensity: CA.int
    , minAlt: nullable feet
    , maxAlt: nullable feet
    }

  fromWire wire =
    { variable: wire.impactVar
    , intensity: wire.intensity
    , minAltitude: present wire.minAlt
    , maxAltitude: present wire.maxAlt
    }

  toWire impact =
    { impactVar: impact.variable
    , intensity: impact.intensity
    , minAlt: Just impact.minAltitude
    , maxAlt: Just impact.maxAltitude
    }

surfaceTemperatureCodec :: JsonCodec SurfaceTemperature
surfaceTemperatureCodec =
  CA.prismaticCodec "SurfaceTemperature" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "SurfaceTemperature"
    { validTime: posixSeconds
    , sfcTemp: celsius
    , maxOrMin: extremeCodec
    }

  fromWire wire =
    { validAt: wire.validTime
    , temperature: wire.sfcTemp
    , extreme: wire.maxOrMin
    }

  toWire reading =
    { validTime: reading.validAt
    , sfcTemp: reading.temperature
    , maxOrMin: reading.extreme
    }

changeTypeCodec :: JsonCodec ChangeType
changeTypeCodec =
  CA.prismaticCodec "ChangeType" parseChangeType printChangeType CA.string

impactVariableCodec :: JsonCodec ImpactVariable
impactVariableCodec =
  CA.prismaticCodec "ImpactVariable" parseImpactVariable printImpactVariable CA.string

extremeCodec :: JsonCodec Extreme
extremeCodec = CA.prismaticCodec "Extreme" parseExtreme printExtreme CA.string

-- | `mostRecent` is a flag written as 1 or 0.
flagCodec :: JsonCodec Boolean
flagCodec = CA.prismaticCodec "Flag" (Just <<< (_ /= 0)) toInt CA.int
  where
  toInt flag = if flag then 1 else 0

-- | The API sends an empty string for a TAF with no remarks, and pads the ones
-- | that have them with a leading space.
nonBlank :: String -> Maybe String
nonBlank = maybeBool (not <<< String.null) <<< String.trim
