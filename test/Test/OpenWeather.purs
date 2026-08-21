module Test.OpenWeather
  ( spec
  ) where

import Prelude

import Data.Either (Either(..))
import Effect.Aff (Aff)
import OpenWeather (WeatherError(..), interpretResponse)
import OpenWeather.Response (CurrentWeather, primaryCondition)
import Test.OpenWeather.Fixtures as Fixtures
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

spec :: Spec Unit
spec = describe "OpenWeather.interpretResponse" do
  describe "failing responses" do
    it "reports the status without consulting the codec" do
      -- The body is HTML. Were the codec to run first this would surface as
      -- MalformedJson, hiding the status the API actually returned.
      interpretResponse 502 Fixtures.gatewayHtml
        `shouldEqual` Left (RequestFailed 502 Fixtures.gatewayHtml)

    it "reports an unauthorized response as its status, not a decode failure" do
      interpretResponse 401 Fixtures.unauthorized
        `shouldEqual` Left (RequestFailed 401 Fixtures.unauthorized)

    it "reports a not-found response as its status" do
      interpretResponse 404 Fixtures.notFound
        `shouldEqual` Left (RequestFailed 404 Fixtures.notFound)

  describe "the success range" do
    it "treats 299 as a success" do
      interpretResponse 299 Fixtures.observed `shouldSucceedWith` "Carrboro"

    it "treats 199 as a failure" do
      interpretResponse 199 Fixtures.observed
        `shouldEqual` Left (RequestFailed 199 Fixtures.observed)

    it "treats 300 as a failure" do
      interpretResponse 300 Fixtures.observed
        `shouldEqual` Left (RequestFailed 300 Fixtures.observed)

  describe "successful responses" do
    it "decodes an observation" do
      case interpretResponse 200 Fixtures.observed of
        Left err -> fail ("expected an observation, got " <> show err)
        Right current -> do
          current.cityName `shouldEqual` "Carrboro"
          current.measurements.humidity `shouldEqual` 79
          (primaryCondition current).main `shouldEqual` "Clouds"

    it "decodes a payload trimmed to the documented minimum" do
      interpretResponse 200 Fixtures.documentedMinimum `shouldSucceedWith` "Carrboro"

    it "decodes an observation carrying precipitation" do
      interpretResponse 200 Fixtures.rainy `shouldSucceedWith` "Carrboro"

    it "rejects an error body arriving with a success status" do
      -- The API is not documented to do this, but the shapes are unrelated
      -- enough that it must not decode as an observation.
      shouldFailToDecode (interpretResponse 200 Fixtures.notFound)

    it "rejects an empty object" do
      shouldFailToDecode (interpretResponse 200 "{}")

    it "distinguishes malformed JSON from an unexpected payload" do
      case interpretResponse 200 "not json at all" of
        Left (MalformedJson _) -> pure unit
        other -> fail ("expected MalformedJson, got " <> show other)

shouldSucceedWith :: Either WeatherError CurrentWeather -> String -> Aff Unit
shouldSucceedWith result expectedCity = case result of
  Left err -> fail ("expected an observation, got " <> show err)
  Right current -> current.cityName `shouldEqual` expectedCity

shouldFailToDecode :: Either WeatherError CurrentWeather -> Aff Unit
shouldFailToDecode = case _ of
  Left (UnexpectedPayload _) -> pure unit
  other -> fail ("expected UnexpectedPayload, got " <> show other)
