module OpenWeather.Url (weatherUrl) where

import Prelude

import App.Env (OpenWeatherEnv)
import App.Http.Query (appendQuery)
import Control.Monad.Reader (class MonadAsk, asks)
import Data.Number.Format (toString)
import Data.Tuple (Tuple(..))
import Geo.Coordinates (Coordinates, lat, lon)

-- | Builds the current-weather request URL for a coordinate.
-- |
-- | The base URL is expected to carry no query string of its own; see
-- | `App.Http.Query.appendQuery`.
weatherUrl :: ∀ r m. MonadAsk (OpenWeatherEnv r) m => Coordinates -> m String
weatherUrl coordinates = do
  apiKey <- asks _.openWeatherApiKey
  base <- asks _.openWeatherBaseUrl

  pure $ appendQuery base
    [ Tuple "lat" (toString (lat coordinates))
    , Tuple "lon" (toString (lon coordinates))
    , Tuple "appid" apiKey
    ]
