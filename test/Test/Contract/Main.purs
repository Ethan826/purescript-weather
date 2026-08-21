-- | Checks that the live APIs still return something our codecs understand.
-- | These are the only tests that would catch either provider changing their
-- | schema, and the only ones that cannot run hermetically.
-- |
-- | They are deliberately *not* part of `spago test`: they need a real
-- | OpenWeather key, the network, and request quota. Run them on purpose:
-- |
-- |     spago test --main Test.Contract.Main
module Test.Contract.Main
  ( main
  ) where

import Prelude

import App.Env (loadEnv)
import App.Monad (AppM, runApp)
import Aviation.Station (IcaoId, StationQuery(..), icaoId, mkIcaoId)
import AviationWeather (getMetars, getTafs, printAviationError)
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
import OpenWeather.Response (primaryCondition)

carrboro :: Maybe Coordinates
carrboro = mkCoordinates
  { lat: 35.954912914101456
  , long: -79.09678130376246
  }

raleighDurham :: Maybe IcaoId
raleighDurham = mkIcaoId "KRDU"

-- | Wide enough that a station reporting hourly is certain to fall inside it,
-- | so an empty result means the codec found nothing rather than the window.
observationWindow :: Number
observationWindow = 3.0

main :: Effect Unit
main = launchAff_ do
  loadFile
  env <- liftEffect loadEnv

  coordinates <- liftEffect $
    maybe (throw "carrboro is not a valid coordinate") pure carrboro
  station <- liftEffect $
    maybe (throw "KRDU is not a valid station identifier") pure raleighDurham

  runApp env do
    checkCurrentWeather coordinates
    checkMetars station
    checkTafs station

  liftEffect $ log "all contract checks passed"

checkCurrentWeather :: Coordinates -> AppM Unit
checkCurrentWeather coordinates = do
  result <- getWeather coordinates
  liftEffect case result of
    Left err -> failed ("OpenWeather: " <> printWeatherError err)
    Right current -> do
      log "OpenWeather contract check passed"
      log $ "  decoded " <> current.cityName
        <> ": "
        <> (primaryCondition current).description

checkMetars :: IcaoId -> AppM Unit
checkMetars station = do
  result <- getMetars
    { query: Stations (NonEmptyArray.singleton station)
    , hours: Just observationWindow
    }
  liftEffect case result of
    Left err -> failed ("AviationWeather METAR: " <> printAviationError err)
    Right reports -> case Array.head reports of
      -- An empty array decodes fine, so it is not a codec failure — but it
      -- also means nothing was checked, which is worth saying out loud.
      Nothing ->
        failed ("AviationWeather returned no observation for " <> icaoId station)
      Just report -> do
        log "AviationWeather METAR contract check passed"
        log $ "  decoded " <> report.raw

checkTafs :: IcaoId -> AppM Unit
checkTafs station = do
  result <- getTafs { query: Stations (NonEmptyArray.singleton station) }
  liftEffect case result of
    Left err -> failed ("AviationWeather TAF: " <> printAviationError err)
    Right forecasts -> case Array.head forecasts of
      Nothing ->
        failed ("AviationWeather returned no forecast for " <> icaoId station)
      Just forecast -> do
        log "AviationWeather TAF contract check passed"
        log $ "  decoded "
          <> show (Array.length forecast.forecasts)
          <> " forecast periods for "
          <> icaoId forecast.site.station

failed :: ∀ a. String -> Effect a
failed reason = throw ("contract check FAILED: " <> reason)
