module OpenWeather
  ( getWeather
  , interpretResponse
  , printWeatherError
  , module App.Http
  ) where

import Prelude

import App.Env (OpenWeatherConfig)
import App.Http (class MonadHttp, HttpError(..))
import Effect.Class (class MonadEffect)
import App.Http as Http
import App.Log (Logging)
import App.Log as Log
import Control.Monad.Reader (class MonadAsk)
import Data.Either (Either(..))
import Data.Log.Tag (TagSet, fromArray, numberTag, tag)
import Geo.Coordinates (Coordinates, lat, lon)
import OpenWeather.Response (CurrentWeather, currentWeatherCodec)
import OpenWeather.Url (weatherUrl)

apiName :: String
apiName = "OpenWeather"

printWeatherError :: HttpError -> String
printWeatherError = Http.printHttpError apiName

-- | Separates error responses from observations by status *before* the codec
-- | runs. Error bodies carry an entirely different shape to observations, so
-- | decoding one would report a decode failure rather than the status the API
-- | actually returned.
interpretResponse :: Int -> String -> Either HttpError CurrentWeather
interpretResponse = Http.interpretJson currentWeatherCodec

getWeather
  :: ∀ r m
   . MonadAsk (Record (OpenWeatherConfig (Logging r))) m
  => MonadEffect m
  => MonadHttp m
  => Coordinates
  -> m (Either HttpError CurrentWeather)
getWeather coordinates = do
  url <- weatherUrl coordinates

  -- The URL carries the API key, so the coordinate is logged instead.
  Log.debug (coordinateTags coordinates) "requesting current weather"

  result <- Http.getJson apiName currentWeatherCodec url

  case result of
    Left _ -> pure unit
    Right current -> Log.debug (tag "city" current.cityName) "decoded observation"

  pure result

coordinateTags :: Coordinates -> TagSet
coordinateTags coordinates = fromArray
  [ numberTag "lat" (lat coordinates)
  , numberTag "lon" (lon coordinates)
  ]
