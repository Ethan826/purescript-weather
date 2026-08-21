module Main
  ( main
  ) where

import Prelude

import App.Env (loadEnv)
import App.Monad (runApp)
import Data.Either (Either(..))
import Data.Maybe (Maybe, maybe)
import Data.Number.Format (toString)
import Dotenv (loadFile)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Exception (throw)
import Geo.Coordinates (Coordinates, mkCoordinates)
import OpenWeather (getWeather, printWeatherError)
import OpenWeather.Response (CurrentWeather, primaryCondition)
import OpenWeather.Units (celsius)

carrboro :: Maybe Coordinates
carrboro = mkCoordinates
  { lat: 35.954912914101456
  , long: -79.09678130376246
  }

summarise :: CurrentWeather -> String
summarise current =
  current.cityName
    <> ": "
    <> (primaryCondition current).description
    <> ", "
    <> toString (celsius current.measurements.temp)
    <> "C"

main :: Effect Unit
main = launchAff_ do
  loadFile
  env <- liftEffect loadEnv
  coordinates <- liftEffect $ maybe (throw "carrboro is not a valid coordinate") pure carrboro
  result <- runApp env (getWeather coordinates)
  liftEffect case result of
    Left err -> throw (printWeatherError err)
    Right current -> log (summarise current)
