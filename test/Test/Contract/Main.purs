-- | Checks that the live OpenWeather API still returns something our codec
-- | understands. This is the only test that would catch OpenWeather changing
-- | their schema, and the only one that cannot run hermetically.
-- |
-- | It is deliberately *not* part of `spago test`: it needs a real API key,
-- | needs the network, and spends request quota. Run it on purpose:
-- |
-- |     spago test --main Test.Contract.Main
module Test.Contract.Main
  ( main
  ) where

import Prelude

import App.Env (loadEnv)
import App.Monad (runApp)
import Data.Either (Either(..))
import Data.Maybe (Maybe, maybe)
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

main :: Effect Unit
main = launchAff_ do
  loadFile
  env <- liftEffect loadEnv
  coordinates <- liftEffect $
    maybe (throw "carrboro is not a valid coordinate") pure carrboro
  result <- runApp env (getWeather coordinates)
  liftEffect case result of
    Left err ->
      throw ("contract check FAILED: " <> printWeatherError err)
    Right current -> do
      log "contract check passed"
      log $ "  decoded " <> current.cityName
        <> ": "
        <> (primaryCondition current).description
