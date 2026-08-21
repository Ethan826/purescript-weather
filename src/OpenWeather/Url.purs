module OpenWeather.Url (weatherUrl) where

import Prelude

import App.Env (OpenWeatherEnv)
import Control.Monad.Reader (class MonadAsk, asks)
import Data.Maybe (Maybe(..))
import Data.Number.Format (toString)
import Data.Tuple (Tuple(..))
import Geo.Coordinates (Coordinates, lat, lon)
import URI.Extra.QueryPairs as Query
import URI.Query as URIQuery

-- | Builds the current-weather request URL for a coordinate.
-- |
-- | The base URL is expected to carry no query string of its own; the query
-- | produced here is appended wholesale, so a base ending in `?...` would
-- | yield a URL with two query strings.
weatherUrl :: ∀ r m. MonadAsk (OpenWeatherEnv r) m => Coordinates -> m String
weatherUrl coordinates = do
  apiKey <- asks _.openWeatherApiKey
  base <- asks _.openWeatherBaseUrl

  pure $ base <> printQuery (query apiKey)

  where
  printQuery =
    URIQuery.print <<< Query.print Query.keyFromString Query.valueFromString

  query apiKey = Query.QueryPairs $ (map Just) <$> pathComponents apiKey

  pathComponents apiKey =
    [ Tuple "lat" (toString (lat coordinates))
    , Tuple "lon" (toString (lon coordinates))
    , Tuple "appid" apiKey
    ]
