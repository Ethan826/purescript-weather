module Test.AviationWeather.Taf
  ( spec
  ) where

import Prelude

import AviationWeather.Cloud (CloudCover(..))
import AviationWeather.Conditions (Visibility(..), WindDirection(..))
import AviationWeather.Taf (ImpactVariable(..), Taf, printChangeType, tafsCodec)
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
import Weather.Units (Feet(..), Knots(..), StatuteMiles(..))

decodeFixture :: String -> Aff (Array Taf)
decodeFixture raw = case jsonParser raw of
  Left err -> throwError (error ("could not parse fixture: " <> err))
  Right json -> decodeJson json

decodeJson :: Json -> Aff (Array Taf)
decodeJson json = case CA.decode tafsCodec json of
  Left err -> throwError (error ("could not decode: " <> CA.printJsonDecodeError err))
  Right forecasts -> pure forecasts

only :: String -> Aff Taf
only raw = do
  forecasts <- decodeFixture raw
  case Array.head forecasts of
    Nothing -> throwError (error "fixture decoded to no forecasts")
    Just forecast -> pure forecast

spec :: Spec Unit
spec = describe "AviationWeather.Taf.tafsCodec" do
  describe "a forecast" do
    it "decodes the fields a forecast is read for" do
      taf <- only Fixtures.forecast
      icaoId taf.site.station `shouldEqual` "KRDU"
      taf.mostRecent `shouldEqual` true
      taf.priority `shouldEqual` 3
      Array.length taf.forecasts `shouldEqual` 5

    it "reads mostRecent as a flag rather than as a number" do
      taf <- only Fixtures.forecast
      taf.mostRecent `shouldEqual` true

    it "trims the remarks the API pads with a leading space" do
      taf <- only Fixtures.forecast
      taf.remarks `shouldEqual` Just "AMD"

    it "reads empty remarks as none at all" do
      taf <- only Fixtures.militaryForecast
      taf.remarks `shouldSatisfy` isNothing

  describe "the forecast periods" do
    it "leaves the opening period without a change type" do
      -- Every later period says how it differs from the one before it; the
      -- first has nothing to differ from, and its fcstChange is null.
      taf <- only Fixtures.forecast
      (Array.head taf.forecasts >>= _.change) `shouldSatisfy` isNothing

    it "decodes the change types of the periods that have them" do
      taf <- only Fixtures.forecast
      -- Named by what they render as: `ChangeType` is exported without its
      -- constructors, so `printChangeType` is what a caller outside the
      -- module can say about one.
      (map printChangeType <<< _.change <$> Array.drop 1 taf.forecasts)
        `shouldEqual` [ Just "TEMPO", Just "FM", Just "FM", Just "FM" ]

    it "reads 6+ as a lower bound on visibility" do
      taf <- only Fixtures.forecast
      (Array.head taf.forecasts >>= _.visibility) `shouldEqual`
        Just (AtLeast (StatuteMiles 6.0))

    it "reads a variable wind in a forecast period" do
      taf <- only Fixtures.forecast
      (Array.index taf.forecasts 1 >>= _.wind.direction) `shouldEqual` Just Variable

    it "decodes a gust" do
      taf <- only Fixtures.forecast
      (Array.index taf.forecasts 1 >>= _.wind.gust) `shouldEqual` Just (Knots 35.0)

  describe "fields the API nulls rather than omits" do
    it "reads an explicit null as no value" do
      -- Unlike a METAR, every documented key is present on every forecast
      -- period; the ones with nothing to report carry null.
      taf <- only Fixtures.forecast
      case Array.head taf.forecasts of
        Nothing -> fail "expected a forecast period"
        Just period -> do
          period.becomingBy `shouldSatisfy` isNothing
          period.probability `shouldSatisfy` isNothing
          period.windShear.height `shouldSatisfy` isNothing
          period.verticalVisibility `shouldSatisfy` isNothing
          period.notDecoded `shouldSatisfy` isNothing

    it "reads a cloud layer with a null base" do
      -- SKC is not in the API's published enumeration of cover values, and a
      -- layer reporting no cloud has no base to go with it.
      taf <- only Fixtures.militaryForecast
      case Array.index taf.forecasts 1 >>= (Array.head <<< _.clouds) of
        Nothing -> fail "expected a cloud layer"
        Just layer -> do
          layer.cover `shouldEqual` SkyClear
          layer.base `shouldSatisfy` isNothing

    it "reads a cloud type where the layer carries one" do
      taf <- only Fixtures.forecast
      case Array.index taf.forecasts 1 >>= (\period -> Array.index period.clouds 2) of
        Nothing -> fail "expected a third cloud layer"
        Just layer -> layer.cloudType `shouldEqual` Just "CB"

  describe "icing and turbulence" do
    it "reads the group the OpenAPI document calls var and the API calls impactVar" do
      taf <- only Fixtures.militaryForecast
      case Array.index taf.forecasts 2 >>= (Array.head <<< _.impacts) of
        Nothing -> fail "expected a turbulence group"
        Just impact -> do
          impact.variable `shouldEqual` Turbulence
          impact.intensity `shouldEqual` 1
          impact.minAltitude `shouldEqual` Just (Feet 6000.0)
          impact.maxAltitude `shouldEqual` Just (Feet 11000.0)

    it "accepts a group whose documented-required altitudes are null" do
      taf <- only Fixtures.militaryForecast
      case Array.index taf.forecasts 3 >>= (Array.head <<< _.impacts) of
        Nothing -> fail "expected a turbulence group"
        Just impact -> do
          impact.minAltitude `shouldSatisfy` isNothing
          impact.maxAltitude `shouldSatisfy` isNothing

    it "reads a becoming period's transition time" do
      taf <- only Fixtures.militaryForecast
      case Array.index taf.forecasts 2 of
        Nothing -> fail "expected a becoming period"
        Just period -> do
          map printChangeType period.change `shouldEqual` Just "BECMG"
          period.becomingBy `shouldSatisfy` (_ /= Nothing)

  describe "round-tripping" do
    it "re-decodes a forecast unchanged" (roundTrips Fixtures.forecast)
    it "re-decodes a military forecast unchanged" (roundTrips Fixtures.militaryForecast)

  describe "payloads that are not forecasts" do
    it "rejects an error body arriving with a success status" do
      case jsonParser Fixtures.errorBody of
        Left err -> fail ("could not parse fixture: " <> err)
        Right json -> case CA.decode tafsCodec json of
          Left _ -> pure unit
          Right _ -> fail "an error body decoded as forecasts"

roundTrips :: String -> Aff Unit
roundTrips raw = do
  forecasts <- decodeFixture raw
  again <- decodeJson (CA.encode tafsCodec forecasts)
  again `shouldEqual` forecasts
