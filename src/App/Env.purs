module App.Env
  ( AviationWeatherConfig
  , AviationWeatherEnv
  , Env
  , OpenWeatherConfig
  , OpenWeatherEnv
  , loadEnv
  ) where

import Prelude

import App.Log (Logging, consoleLogger, logLevelFromString)
import Data.Log.Level (LogLevel(..))
import Data.Maybe (maybe)
import Effect (Effect)
import Effect.Exception (throw)
import Node.Process (lookupEnv)

-- | The slice of the environment needed to reach the OpenWeather API.
type OpenWeatherConfig r =
  ( openWeatherApiKey :: String
  , openWeatherBaseUrl :: String
  | r
  )

type OpenWeatherEnv r = { | OpenWeatherConfig r }

-- | The slice of the environment needed to reach the AviationWeather API.
-- |
-- | There is no key: the API is open, and its OpenAPI document declares no
-- | security scheme. It declares no server either, so the base URL still has to
-- | be configured rather than assumed.
type AviationWeatherConfig r =
  ( aviationWeatherBaseUrl :: String
  | r
  )

type AviationWeatherEnv r = { | AviationWeatherConfig r }

-- | Everything the application carries. Individual functions ask for the rows
-- | they use rather than for this.
type Env = Record (OpenWeatherConfig (AviationWeatherConfig (Logging ())))

loadEnv :: Effect Env
loadEnv = do
  openWeatherApiKey <- requireEnv openWeatherApiKeyEnv
  openWeatherBaseUrl <- requireEnv openWeatherBaseUrlEnv
  aviationWeatherBaseUrl <- requireEnv aviationWeatherBaseUrlEnv
  logger <- consoleLogger <$> loadLogLevel
  pure
    { openWeatherApiKey
    , openWeatherBaseUrl
    , aviationWeatherBaseUrl
    , logger
    }

requireEnv :: String -> Effect String
requireEnv name =
  lookupEnv name >>= maybe throwIfUnset pure
  where
  throwIfUnset = (throw $ name <> " must be set")

-- | Unset means `Info`; set but unrecognised is a mistake worth failing on.
loadLogLevel :: Effect LogLevel
loadLogLevel =
  lookupEnv logLevelEnv >>= maybe
    (pure Info)
    parseLogLevel
  where
  parseLogLevel raw =
    maybe
      (throw $ unrecognised raw)
      pure
      (logLevelFromString raw)

  unrecognised raw =
    logLevelEnv
      <> " is not a log level: "
      <> raw
      <> " (expected trace, debug, info, warn or error)"

openWeatherApiKeyEnv :: String
openWeatherApiKeyEnv = "OPEN_WEATHER_API_KEY"

openWeatherBaseUrlEnv :: String
openWeatherBaseUrlEnv = "OPEN_WEATHER_BASE_URL"

aviationWeatherBaseUrlEnv :: String
aviationWeatherBaseUrlEnv = "AVIATION_WEATHER_BASE_URL"

logLevelEnv :: String
logLevelEnv = "LOG_LEVEL"
