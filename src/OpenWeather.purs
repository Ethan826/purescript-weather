module OpenWeather
  ( WeatherError(..)
  , getWeather
  , interpretResponse
  , printWeatherError
  ) where

import Prelude

import App.Env (OpenWeatherConfig)
import App.Log (Logging)
import App.Log as Log
import Control.Monad.Reader (class MonadAsk)
import Data.Argonaut.Parser (jsonParser)
import Data.Bifunctor (lmap)
import Data.Codec.Argonaut (JsonDecodeError)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.HTTP.Method (Method(..))
import Data.Log.Tag (TagSet, fromArray, intTag, numberTag, tag)
import Data.Show.Generic (genericShow)
import Effect.Aff.Class (class MonadAff, liftAff)
import Fetch (fetch)
import Geo.Coordinates (Coordinates, lat, lon)
import OpenWeather.Response (CurrentWeather, currentWeatherCodec)
import OpenWeather.Url (weatherUrl)

data WeatherError
  = RequestFailed Int String
  | MalformedJson String
  | UnexpectedPayload JsonDecodeError

derive instance Eq WeatherError
derive instance Generic WeatherError _

instance Show WeatherError where
  show = genericShow

printWeatherError :: WeatherError -> String
printWeatherError = case _ of
  RequestFailed status body ->
    "OpenWeather returned " <> show status <> ": " <> body
  MalformedJson err ->
    "OpenWeather returned invalid JSON: " <> err
  UnexpectedPayload err ->
    "Unexpected OpenWeather payload: " <> CA.printJsonDecodeError err

-- | Separates error responses from observations by status *before* the codec
-- | runs. Error bodies carry an entirely different shape to observations, so
-- | decoding one would report a decode failure rather than the status the API
-- | actually returned.
interpretResponse :: Int -> String -> Either WeatherError CurrentWeather
interpretResponse status body
  | status >= 200 && status < 300 = do
      json <- lmap MalformedJson (jsonParser body)
      lmap UnexpectedPayload (CA.decode currentWeatherCodec json)
  | otherwise = Left (RequestFailed status body)

getWeather
  :: ∀ r m
   . MonadAsk (Record (OpenWeatherConfig (Logging r))) m
  => MonadAff m
  => Coordinates
  -> m (Either WeatherError CurrentWeather)
getWeather coordinates = do
  url <- weatherUrl coordinates

  -- The URL carries the API key, so the coordinate is logged instead.
  Log.debug (coordinateTags coordinates) "requesting current weather"

  { status, text } <- liftAff $
    fetch url
      { method: GET
      , headers: { "Content-Type": "application/json" }
      }

  result <- interpretResponse status <$> liftAff text

  case result of
    Left err ->
      Log.warn (intTag "status" status) (printWeatherError err)
    Right current ->
      Log.debug (tag "city" current.cityName) "decoded observation"

  pure result

coordinateTags :: Coordinates -> TagSet
coordinateTags coordinates = fromArray
  [ numberTag "lat" (lat coordinates)
  , numberTag "lon" (lon coordinates)
  ]
