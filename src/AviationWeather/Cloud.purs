module AviationWeather.Cloud
  ( CloudCover(..)
  , CloudLayer
  , cloudLayerCodec
  , cloudsCodec
  , printCloudCover
  ) where

import Prelude

import App.Codec (nullable, present)
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Record as CAR
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Weather.Units (Feet, feet)

-- | How much of the sky a layer covers.
-- |
-- | `SkyClear` is not in the API's published enumeration, which lists only
-- | CLR, CAVOK, FEW, SCT, BKN, OVC and OVX — but TAFs return `SKC` routinely,
-- | so a codec built from the document alone fails on ordinary payloads.
data CloudCover
  = Clear
  | SkyClear
  | CeilingAndVisibilityOk
  | Few
  | Scattered
  | Broken
  | Overcast
  | Obscured

derive instance Eq CloudCover
derive instance Ord CloudCover
derive instance Generic CloudCover _

instance Show CloudCover where
  show = genericShow

printCloudCover :: CloudCover -> String
printCloudCover = case _ of
  Clear -> "CLR"
  SkyClear -> "SKC"
  CeilingAndVisibilityOk -> "CAVOK"
  Few -> "FEW"
  Scattered -> "SCT"
  Broken -> "BKN"
  Overcast -> "OVC"
  Obscured -> "OVX"

parseCloudCover :: String -> Maybe CloudCover
parseCloudCover = case _ of
  "CLR" -> Just Clear
  "SKC" -> Just SkyClear
  "CAVOK" -> Just CeilingAndVisibilityOk
  "FEW" -> Just Few
  "SCT" -> Just Scattered
  "BKN" -> Just Broken
  "OVC" -> Just Overcast
  "OVX" -> Just Obscured
  _ -> Nothing

type CloudLayer =
  { cover :: CloudCover
  , base :: Maybe Feet
  , top :: Maybe Feet
  , cloudType :: Maybe String
  }

-- | `base` is documented as required, but a layer that reports no cloud at all
-- | — `SKC`, `CLR` — has no base to report, and sends null instead. `type`,
-- | which carries `CB` or `TCU`, is not documented at all and is absent from
-- | METAR layers entirely.
cloudLayerCodec :: JsonCodec CloudLayer
cloudLayerCodec = CA.prismaticCodec "CloudLayer" (Just <<< fromWire) toWire wireCodec
  where
  wireCodec = CAR.object "CloudLayer"
    { cover: coverCodec
    , base: nullable feet
    , top: nullable feet
    , type: nullable CA.string
    }

  fromWire wire =
    { cover: wire.cover
    , base: present wire.base
    , top: present wire.top
    , cloudType: present wire."type"
    }

  toWire layer =
    { cover: layer.cover
    , base: Just layer.base
    , top: Just layer.top
    , type: Just layer.cloudType
    }

coverCodec :: JsonCodec CloudCover
coverCodec =
  CA.prismaticCodec "CloudCover" parseCloudCover printCloudCover CA.string

-- | Absent clouds and an empty array both mean "nothing reported"; a clear sky
-- | arrives as an empty array, and a report with no cloud group at all omits
-- | the key.
cloudsCodec :: CAR.Optional (Maybe (Array CloudLayer))
cloudsCodec = nullable (CA.array cloudLayerCodec)
