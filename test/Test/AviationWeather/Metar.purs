module Test.AviationWeather.Metar
  ( spec
  ) where

import Prelude

import AviationWeather.Cloud (CloudCover(..))
import AviationWeather.Conditions (Visibility(..), WindDirection(..))
import AviationWeather.Metar (FlightCategory(..), Metar, MetarType(..), metarsCodec)
import Aviation.Station (icaoId)
import Control.Monad.Error.Class (throwError)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), isNothing)
import Effect.Aff (Aff)
import Effect.Exception (error)
import Test.AviationWeather.Fixtures as Fixtures
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Weather.Units (Celsius(..), Feet(..), Hectopascals(..), Inches(..), Knots(..), Meters(..), StatuteMiles(..))

decodeFixture :: String -> Aff (Array Metar)
decodeFixture raw = case jsonParser raw of
  Left err -> throwError (error ("could not parse fixture: " <> err))
  Right json -> decodeJson json

decodeJson :: Json -> Aff (Array Metar)
decodeJson json = case CA.decode metarsCodec json of
  Left err -> throwError (error ("could not decode: " <> CA.printJsonDecodeError err))
  Right reports -> pure reports

only :: String -> Aff Metar
only raw = do
  reports <- decodeFixture raw
  case Array.head reports of
    Nothing -> throwError (error "fixture decoded to no reports")
    Just report -> pure report

spec :: Spec Unit
spec = describe "AviationWeather.Metar.metarsCodec" do
  describe "an observation" do
    it "decodes the fields a report is read for" do
      report <- only Fixtures.observed
      icaoId report.site.station `shouldEqual` "KRDU"
      report.site.name `shouldEqual` "Raleigh-Durham Intl, NC, US"
      report.site.elevation `shouldEqual` Meters 121.0
      report.reportType `shouldEqual` Speci
      report.temperature `shouldEqual` Just (Celsius 25.0)
      report.dewpoint `shouldEqual` Just (Celsius 22.2)
      report.wind.direction `shouldEqual` Just (FromDegrees 120)
      report.wind.speed `shouldEqual` Just (Knots 8.0)
      report.altimeter `shouldEqual` Just (Hectopascals 1016.7)
      report.flightCategory `shouldEqual` Just MVFR

    it "decodes lat and lon through the Coordinates smart constructor" do
      report <- only Fixtures.observed
      show report.site.coordinates `shouldEqual`
        "(Coordinates { lat: 35.8923, long: -78.782 })"

    it "keeps the raw report alongside the decoded one" do
      report <- only Fixtures.observed
      report.raw `shouldSatisfy` (_ /= "")

    it "decodes every cloud layer in order" do
      report <- only Fixtures.observed
      (_.cover <$> report.clouds) `shouldEqual`
        [ Scattered, Broken, Broken, Overcast ]
      (_.base <$> report.clouds) `shouldEqual`
        [ Just (Feet 1600.0)
        , Just (Feet 3000.0)
        , Just (Feet 11000.0)
        , Just (Feet 25000.0)
        ]

  describe "fields the API omits rather than nulls" do
    it "decodes a report carrying almost nothing" do
      -- Every absent field is missing from the object entirely. A codec built
      -- only for explicit nulls would fail here.
      report <- only Fixtures.sparse
      report.temperature `shouldSatisfy` isNothing
      report.dewpoint `shouldSatisfy` isNothing
      report.wind.direction `shouldSatisfy` isNothing
      report.wind.speed `shouldSatisfy` isNothing
      report.visibility `shouldSatisfy` isNothing
      report.altimeter `shouldSatisfy` isNothing
      report.flightCategory `shouldSatisfy` isNothing
      report.clouds `shouldEqual` []
      report.presentWeather `shouldEqual` Just "TS"

    it "reads a clear sky as no layers rather than as a missing group" do
      report <- only Fixtures.variableWind
      report.clouds `shouldEqual` []

  describe "the fields only a busy observation carries" do
    it "decodes vertical visibility, pressures and precipitation" do
      report <- only Fixtures.richest
      report.verticalVisibility `shouldEqual` Just (Feet 17.0)
      report.seaLevelPressure `shouldEqual` Just (Hectopascals 1017.6)
      report.pressureTendency `shouldEqual` Just (Hectopascals 2.2)
      report.precipitation.lastHour `shouldEqual` Just (Inches 3.22)
      report.precipitation.lastThreeHours `shouldEqual` Just (Inches 3.57)
      report.precipitation.lastSixHours `shouldSatisfy` isNothing
      report.wind.gust `shouldEqual` Just (Knots 20.0)
      report.flightCategory `shouldEqual` Just LIFR

    it "decodes an obscured sky" do
      report <- only Fixtures.richest
      (_.cover <$> report.clouds) `shouldEqual` [ Obscured ]

  describe "wind direction and visibility" do
    it "reads VRB as a variable direction rather than a bearing" do
      report <- only Fixtures.variableWind
      report.wind.direction `shouldEqual` Just Variable

    it "reads 10+ as a lower bound" do
      report <- only Fixtures.variableWind
      report.visibility `shouldEqual` Just (AtLeast (StatuteMiles 10.0))

    it "reads a fractional visibility as the decimal the API sends" do
      -- The raw report says 1/2SM; the JSON says 0.5.
      report <- only Fixtures.lowVisibility
      report.visibility `shouldEqual` Just (Exactly (StatuteMiles 0.5))

  describe "the report type" do
    it "distinguishes a special report from a routine one" do
      routine <- only Fixtures.variableWind
      special <- only Fixtures.observed
      routine.reportType `shouldEqual` Metar
      special.reportType `shouldEqual` Speci

  describe "round-tripping" do
    it "re-decodes an observation unchanged" (roundTrips Fixtures.observed)
    it "re-decodes a busy observation unchanged" (roundTrips Fixtures.richest)
    it "re-decodes a sparse observation unchanged" (roundTrips Fixtures.sparse)
    it "re-decodes a variable wind unchanged" (roundTrips Fixtures.variableWind)

  describe "payloads that are not observations" do
    it "rejects an error body arriving with a success status" do
      case jsonParser Fixtures.errorBody of
        Left err -> fail ("could not parse fixture: " <> err)
        Right json -> case CA.decode metarsCodec json of
          Left _ -> pure unit
          Right _ -> fail "an error body decoded as observations"

roundTrips :: String -> Aff Unit
roundTrips raw = do
  reports <- decodeFixture raw
  again <- decodeJson (CA.encode metarsCodec reports)
  again `shouldEqual` reports
