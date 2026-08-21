module Main
  ( main
  ) where

import Prelude

import App.Env (loadEnv)
import App.Monad (runApp)
import Aviation.Station (IcaoId, StationQuery(..), icaoId, mkIcaoId)
import AviationWeather (getMetars, printAviationError)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Dotenv (loadFile)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Exception (throw)
import Geo.Coordinates (Coordinates, mkCoordinates)
import OpenWeather (getWeather, printWeatherError)
import OpenWeather.Response (CurrentWeather, primaryCondition)
import Weather.Units (display, kelvinToFahrenheit)

carrboro :: Maybe Coordinates
carrboro = mkCoordinates
  { lat: 35.954912914101456
  , long: -79.09678130376246
  }

raleighDurham :: Maybe IcaoId
raleighDurham = mkIcaoId "KRDU"

-- | Far enough back to cover a station that reports hourly. The API's own
-- | default of 1.5 hours can fall between two reports and return nothing.
observationWindow :: Number
observationWindow = 2.0

summarise :: CurrentWeather -> String
summarise current =
  current.cityName
    <> ": "
    <> (primaryCondition current).description
    <> ", "
    <> display (kelvinToFahrenheit current.measurements.temp)

main :: Effect Unit
main = launchAff_ do
  loadFile
  env <- liftEffect loadEnv

  coordinates <- liftEffect $
    maybe (throw "carrboro is not a valid coordinate") pure carrboro
  station <- liftEffect $
    maybe (throw "KRDU is not a valid station identifier") pure raleighDurham

  runApp env do
    current <- getWeather coordinates
    liftEffect case current of
      Left err -> throw (printWeatherError err)
      Right observation -> log (summarise observation)

    observations <- getMetars
      { query: Stations (NonEmptyArray.singleton station)
      , hours: Just observationWindow
      }
    liftEffect case observations of
      Left err -> throw (printAviationError err)
      Right reports -> case Array.head reports of
        Nothing -> log (icaoId station <> ": no observation in the last 2 hours")
        Just report -> log report.raw
