module AviationWeather.Url
  ( metarUrl
  , printBoundingBox
  , tafUrl
  ) where

import Prelude

import App.Env (AviationWeatherEnv)
import App.Http.Query (appendQuery)
import Aviation.Station (StationQuery(..), icaoId, stateCode)
import Control.Monad.Reader (class MonadAsk, asks)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), maybe)
import Data.Number.Format (toString)
import Data.String as String
import Data.Tuple (Tuple(..))
import Geo.BoundingBox (BoundingBox, northEast, southWest)
import Geo.Coordinates (lat, lon)

-- | Builds the METAR request URL.
-- |
-- | `hours` is how far back to search; the API defaults it to 1.5, which is
-- | short enough to return nothing for a station reporting hourly on a bad
-- | minute, so callers say what they mean.
metarUrl
  :: ∀ r m
   . MonadAsk (AviationWeatherEnv r) m
  => { query :: StationQuery, hours :: Maybe Number }
  -> m String
metarUrl request = dataUrl "metar" $
  stationParameters request.query
    <> maybe [] (\hours -> [ Tuple "hours" (toString hours) ]) request.hours

-- | Builds the TAF request URL.
tafUrl
  :: ∀ r m
   . MonadAsk (AviationWeatherEnv r) m
  => { query :: StationQuery }
  -> m String
tafUrl request = dataUrl "taf" (stationParameters request.query)

-- | Every endpoint hangs off the same base and takes `format`.
-- |
-- | `format` is always sent: the API defaults it to `raw`, which answers with
-- | plain text rather than JSON, so leaving it off yields a successful response
-- | that no codec can read.
dataUrl
  :: ∀ r m
   . MonadAsk (AviationWeatherEnv r) m
  => String
  -> Array (Tuple String String)
  -> m String
dataUrl endpoint parameters = do
  base <- asks _.aviationWeatherBaseUrl
  pure $ appendQuery (joinPath base endpoint)
    (parameters <> [ Tuple "format" "json" ])

-- | The base URL names the API, not the endpoint, so the two are joined here
-- | rather than configured apart. A trailing slash on the base is tolerated.
joinPath :: String -> String -> String
joinPath base endpoint =
  case String.stripSuffix (String.Pattern "/") base of
    Just trimmed -> trimmed <> "/" <> endpoint
    Nothing -> base <> "/" <> endpoint

stationParameters :: StationQuery -> Array (Tuple String String)
stationParameters = case _ of
  Stations stations ->
    [ Tuple "ids" (String.joinWith "," (icaoId <$> NonEmptyArray.toArray stations)) ]
  InState code ->
    [ Tuple "ids" ("@" <> stateCode code) ]
  Within box ->
    [ Tuple "bbox" (printBoundingBox box) ]

-- | The API takes the corners as `lat0,lon0,lat1,lon1`, south-west first.
printBoundingBox :: BoundingBox -> String
printBoundingBox box =
  String.joinWith ","
    (Array.concatMap corner [ southWest box, northEast box ])
  where
  corner coordinates = [ toString (lat coordinates), toString (lon coordinates) ]
