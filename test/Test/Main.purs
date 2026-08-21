module Test.Main
  ( main
  ) where

import Prelude

import Effect (Effect)
import Effect.Aff (launchAff_)
import Test.App.Codec as Codec
import Test.App.Http as Http
import Test.App.Log as Log
import Test.Aviation.Station as Station
import Test.AviationWeather.Conditions as Conditions
import Test.AviationWeather.Metar as Metar
import Test.AviationWeather.Taf as Taf
import Test.Geo.BoundingBox as BoundingBox
import Test.Geo.Coordinates as Coordinates
import Test.OpenWeather as OpenWeather
import Test.OpenWeather.Response as Response
import Test.OpenWeather.Url as Url
import Test.Weather.Units as Units
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)

main :: Effect Unit
main = launchAff_ $ runSpec [ consoleReporter ] do
  Log.spec
  Codec.spec
  Http.spec
  Coordinates.spec
  BoundingBox.spec
  Units.spec
  Station.spec
  Url.spec
  Response.spec
  OpenWeather.spec
  Conditions.spec
  Metar.spec
  Taf.spec
