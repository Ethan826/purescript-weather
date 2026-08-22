module Test.AviationWeather.Conditions
  ( spec
  ) where

import Prelude

import AviationWeather.Conditions (Visibility(..), WindDirection(..), visibilityCodec, windDirectionCodec)
import Data.Argonaut.Parser (jsonParser)
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..), isLeft)
import Effect.Aff (Aff)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Weather.Units (StatuteMiles(..))

decodes :: ∀ a. Eq a => Show a => JsonCodec a -> String -> a -> Aff Unit
decodes codec raw expected = case jsonParser raw of
  Left err -> fail ("could not parse " <> raw <> ": " <> err)
  Right json -> case CA.decode codec json of
    Left err -> fail ("could not decode " <> raw <> ": " <> CA.printJsonDecodeError err)
    Right actual -> actual `shouldEqual` expected

rejects :: ∀ a. Show a => JsonCodec a -> String -> Aff Unit
rejects codec raw = case jsonParser raw of
  Left err -> fail ("could not parse " <> raw <> ": " <> err)
  Right json -> CA.decode codec json `shouldSatisfy` isLeft

spec :: Spec Unit
spec = describe "AviationWeather.Conditions" do
  describe "windDirectionCodec" do
    it "reads a bearing" do
      decodes windDirectionCodec "230" (FromDegrees 230)

    it "reads VRB as a variable direction" do
      decodes windDirectionCodec "\"VRB\"" Variable

    it "accepts calm as zero" do
      decodes windDirectionCodec "0" (FromDegrees 0)

    it "accepts a full circle as 360" do
      decodes windDirectionCodec "360" (FromDegrees 360)

    it "rejects a bearing outside the circle" do
      rejects windDirectionCodec "361"
      rejects windDirectionCodec "-1"

    it "rejects a string it does not recognize" do
      rejects windDirectionCodec "\"CALM\""

    it "round-trips both shapes" do
      roundTrips windDirectionCodec Variable
      roundTrips windDirectionCodec (FromDegrees 230)

  describe "visibilityCodec" do
    it "reads a whole number of miles" do
      decodes visibilityCodec "3" (Exactly (StatuteMiles 3.0))

    it "reads a decimal" do
      decodes visibilityCodec "1.5" (Exactly (StatuteMiles 1.5))

    it "reads the decimal a fractional report arrives as" do
      -- A 1/4SM observation reaches the JSON as 0.25.
      decodes visibilityCodec "0.25" (Exactly (StatuteMiles 0.25))

    it "reads a METAR's ceiling as a lower bound" do
      decodes visibilityCodec "\"10+\"" (AtLeast (StatuteMiles 10.0))

    it "reads a TAF's ceiling as a lower bound" do
      decodes visibilityCodec "\"6+\"" (AtLeast (StatuteMiles 6.0))

    it "reads a fraction written as a string" do
      -- The JSON has so far always carried the decimal, but the field is
      -- documented only as "number or string", and the raw report the number
      -- was derived from writes it as a fraction.
      decodes visibilityCodec "\"1/4\"" (Exactly (StatuteMiles 0.25))
      decodes visibilityCodec "\"3/4\"" (Exactly (StatuteMiles 0.75))

    it "reads a whole number and a fraction" do
      decodes visibilityCodec "\"1 1/2\"" (Exactly (StatuteMiles 1.5))
      decodes visibilityCodec "\"2 1/4\"" (Exactly (StatuteMiles 2.25))

    it "reads a bounded fraction" do
      decodes visibilityCodec "\"1 1/2+\"" (AtLeast (StatuteMiles 1.5))

    it "reads a number sent as a string" do
      decodes visibilityCodec "\"7\"" (Exactly (StatuteMiles 7.0))

    it "rejects a fraction over zero" do
      rejects visibilityCodec "\"1/0\""

    it "rejects a string that is not a distance" do
      rejects visibilityCodec "\"unlimited\""
      rejects visibilityCodec "\"\""

    it "round-trips both shapes" do
      roundTrips visibilityCodec (Exactly (StatuteMiles 2.5))
      roundTrips visibilityCodec (AtLeast (StatuteMiles 10.0))

roundTrips :: ∀ a. Eq a => Show a => JsonCodec a -> a -> Aff Unit
roundTrips codec value =
  CA.decode codec (CA.encode codec value) `shouldEqual` Right value
