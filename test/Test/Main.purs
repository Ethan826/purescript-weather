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
import Test.AviationWeather.Client as Client
import Test.AviationWeather.Conditions as Conditions
import Test.AviationWeather.Metar as Metar
import Test.AviationWeather.Taf as Taf
import Test.AviationWeather.Url as AviationUrl
import Test.Geo.BoundingBox as BoundingBox
import Test.Geo.Coordinates as Coordinates
import Test.OpenWeather as OpenWeather
import Test.OpenWeather.Client as OpenWeatherClient
import Test.OpenWeather.Response as Response
import Test.OpenWeather.Url as Url
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner (runSpec)
import Test.Weather.Units as Units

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
  OpenWeatherClient.spec
  AviationUrl.spec
  Conditions.spec
  Metar.spec
  Taf.spec
  Client.spec
