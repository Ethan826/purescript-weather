module Test.Main
  ( main
  ) where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.App.Log as Log
import Test.Geo.Coordinates as Coordinates
import Test.OpenWeather as OpenWeather
import Test.OpenWeather.Response as Response
import Test.OpenWeather.Units as Units
import Test.OpenWeather.Url as Url
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  Log.spec
  Coordinates.spec
  Units.spec
  Url.spec
  Response.spec
  OpenWeather.spec
