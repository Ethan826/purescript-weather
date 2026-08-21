module App.Env
  ( Env
  , loadEnv
  ) where

import Prelude

import Data.Maybe (maybe)
import Effect (Effect)
import Effect.Exception (throw)
import Node.Process (lookupEnv)

type Env =
  { openWeatherApiKey :: String
  , openWeatherBaseUrl :: String
  }

loadEnv :: Effect Env
loadEnv =
  { openWeatherApiKey: _
  , openWeatherBaseUrl: _
  }
    <$> requireEnv openWeatherApiKeyEnv
    <*> requireEnv openWeatherBaseUrlEnv

requireEnv :: String -> Effect String
requireEnv name =
  lookupEnv name >>= maybe throwIfUnset pure
  where
  throwIfUnset = (throw $ name <> " must be set")

openWeatherApiKeyEnv :: String
openWeatherApiKeyEnv = "OPEN_WEATHER_API_KEY"

openWeatherBaseUrlEnv :: String
openWeatherBaseUrlEnv = "OPEN_WEATHER_BASE_URL"
