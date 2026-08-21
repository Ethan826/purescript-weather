module Test.OpenWeather.Response
  ( spec
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Parser (jsonParser)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), isJust, isNothing)
import Effect.Aff (Aff)
import Effect.Exception (error)
import OpenWeather.Response (CurrentWeather, currentWeatherCodec, primaryCondition)
import Test.OpenWeather.Fixtures as Fixtures
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

decodeFixture :: String -> Aff CurrentWeather
decodeFixture raw = case jsonParser raw of
  Left err -> throwError (error ("could not parse fixture: " <> err))
  Right json -> decodeJson json

decodeJson :: Json -> Aff CurrentWeather
decodeJson json = case CA.decode currentWeatherCodec json of
  Left err -> throwError (error ("could not decode: " <> CA.printJsonDecodeError err))
  Right current -> pure current

spec :: Spec Unit
spec = describe "OpenWeather.Response.currentWeatherCodec" do
  describe "an observed payload" do
    it "decodes the fields the application reads" do
      current <- decodeFixture Fixtures.observed
      current.cityName `shouldEqual` "Carrboro"
      current.measurements.humidity `shouldEqual` 79
      current.cloudiness `shouldEqual` 49
      current.visibility `shouldEqual` Just 10000
      (primaryCondition current).description `shouldEqual` "scattered clouds"

    it "decodes coord through the Coordinates smart constructor" do
      current <- decodeFixture Fixtures.observed
      show current.coordinates `shouldEqual`
        "(Coordinates { lat: 35.9549, long: -79.0968 })"

  describe "documented-optional fields" do
    it "accepts a payload with every optional field omitted" do
      current <- decodeFixture Fixtures.documentedMinimum
      current.measurements.tempMin `shouldSatisfy` isNothing
      current.measurements.tempMax `shouldSatisfy` isNothing
      current.measurements.seaLevel `shouldSatisfy` isNothing
      current.visibility `shouldSatisfy` isNothing
      current.wind.gust `shouldSatisfy` isNothing
      current.sun.country `shouldSatisfy` isNothing
      current.rain `shouldSatisfy` isNothing

    it "reads precipitation from the 1h key" do
      current <- decodeFixture Fixtures.rainy
      current.rain `shouldSatisfy` isJust
      (_.lastHour <$> current.rain) `shouldEqual` Just (Just 2.31)
      (_.lastThreeHours <$> current.rain) `shouldEqual` Just Nothing

  describe "round-tripping" do
    it "re-decodes an observed payload unchanged" (roundTrips Fixtures.observed)
    it "re-decodes a minimal payload unchanged" (roundTrips Fixtures.documentedMinimum)
    it "re-decodes a rainy payload unchanged" (roundTrips Fixtures.rainy)

roundTrips :: String -> Aff Unit
roundTrips raw = do
  current <- decodeFixture raw
  again <- decodeJson (CA.encode currentWeatherCodec current)
  again `shouldEqual` current
