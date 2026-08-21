module OpenWeather
  ( WeatherError(..)
  , getWeather
  , printWeatherError
  ) where

import Prelude

import App.Monad (AppM)
import Control.Monad.Reader (asks)
import Data.Argonaut.Parser (jsonParser)
import Data.Bifunctor (lmap)
import Data.Codec.Argonaut (JsonDecodeError)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Maybe (Maybe(..))
import Data.Number.Format (toString)
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (liftAff)
import Fetch (fetch)
import Geo.Coordinates (Coordinates, lat, long)
import OpenWeather.Response (CurrentWeather, currentWeatherCodec)
import URI.Extra.QueryPairs as Query
import URI.Query as URIQuery

-- | Error responses carry an entirely different shape to observations, so they
-- | are separated out by status before the codec ever sees the body.
data WeatherError
  = RequestFailed Int String
  | MalformedJson String
  | UnexpectedPayload JsonDecodeError

printWeatherError :: WeatherError -> String
printWeatherError = case _ of
  RequestFailed status body ->
    "OpenWeather returned " <> show status <> ": " <> body
  MalformedJson err ->
    "OpenWeather returned invalid JSON: " <> err
  UnexpectedPayload err ->
    "Unexpected OpenWeather payload: " <> CA.printJsonDecodeError err

getWeather :: Coordinates -> AppM (Either WeatherError CurrentWeather)
getWeather coordinates = do
  url <- weatherUrl coordinates

  { status, text } <- liftAff $
    fetch url
      { method: GET
      , headers: { "Content-Type": "application/json" }
      }

  body <- liftAff text

  pure $
    if status >= 200 && status < 300 then decode body
    else Left (RequestFailed status body)

  where
  decode body = do
    json <- lmap MalformedJson (jsonParser body)
    lmap UnexpectedPayload (CA.decode currentWeatherCodec json)

weatherUrl :: Coordinates -> AppM String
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
    , Tuple "lon" (toString (long coordinates))
    , Tuple "appid" apiKey
    ]
