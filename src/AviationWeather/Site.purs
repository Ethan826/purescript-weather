-- | The station a report came from. METARs and TAFs describe it identically.
module AviationWeather.Site
  ( Site
  , SiteWire
  , fromSiteWire
  , icaoIdCodec
  , toSiteWire
  ) where

import Prelude

import Aviation.Station (IcaoId, icaoId, mkIcaoId)
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Maybe (Maybe)
import Geo.Coordinates (Coordinates, lat, lon, mkCoordinates)
import Weather.Units (Meters)

type Site =
  { station :: IcaoId
  , coordinates :: Coordinates
  , elevation :: Meters
  , name :: String
  }

-- | The site's fields sit alongside the report's own rather than nested under
-- | a key of their own, so there is no object here for a codec to describe.
-- | Each payload lists these five fields in its own wire record and converts
-- | them through the pair below; the row is left open so a wire record carrying
-- | the rest of a report can be passed whole.
type SiteWire r =
  { icaoId :: IcaoId
  , lat :: Number
  , lon :: Number
  , elev :: Meters
  , name :: String
  | r
  }

-- | Fails when the coordinate is out of range, since `mkCoordinates` is what
-- | decides that; a bad pair from the API is then a decode error rather than a
-- | `Coordinates` that should not exist.
fromSiteWire :: ∀ r. SiteWire r -> Maybe Site
fromSiteWire wire =
  { station: wire.icaoId
  , coordinates: _
  , elevation: wire.elev
  , name: wire.name
  } <$> mkCoordinates { lat: wire.lat, long: wire.lon }

toSiteWire :: Site -> SiteWire ()
toSiteWire site =
  { icaoId: site.station
  , lat: lat site.coordinates
  , lon: lon site.coordinates
  , elev: site.elevation
  , name: site.name
  }

-- | Reuses `mkIcaoId`, so a malformed identifier from the API is a decode
-- | error rather than a bad `IcaoId`.
icaoIdCodec :: JsonCodec IcaoId
icaoIdCodec = CA.prismaticCodec "IcaoId" mkIcaoId icaoId CA.string
