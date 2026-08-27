module Test.Weather.Units
  ( spec
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Parser (jsonParser)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.Newtype (class Newtype, unwrap)
import Data.Number (abs)
import Data.Time.Duration (Seconds(..))
import Effect.Aff (Aff)
import Effect.Exception (error)
import Temporal.Instant as Instant
import Temporal.ZonedDateTime as ZonedDateTime
import Weather.Units (Celsius(..), Fahrenheit(..), Feet(..), Kelvin(..), Meters(..), celsiusToFahrenheit, celsiusToKelvin, display, fahrenheitToCelsius, fahrenheitToKelvin, feetToMeters, kelvin, kelvinToCelsius, kelvinToFahrenheit, metersToFeet, posixSeconds, secondsOffset)
import Test.QuickCheck ((<?>))
import Test.QuickCheck.Gen (choose)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Test.Spec.QuickCheck (quickCheck)

-- | Scale conversions multiply, so exact equality would only ever test the
-- | float representation. A nanodegree is far below anything OpenWeather
-- | reports.
tolerance :: Number
tolerance = 1.0e-9

close :: Number -> Number -> Boolean
close expected actual = abs (expected - actual) < tolerance

-- | `shouldEqual` for a newtype over `Number`, up to `tolerance`.
shouldBeAbout :: ∀ a. Newtype a Number => Show a => a -> a -> Aff Unit
shouldBeAbout actual expected =
  unless (close (unwrap expected) (unwrap actual)) do
    fail (show actual <> " ≠ " <> show expected <> " (within " <> show tolerance <> ")")

decode :: ∀ a. CA.JsonCodec a -> String -> Aff a
decode codec raw = case jsonParser raw of
  Left err -> throwError (error ("could not parse " <> raw <> ": " <> err))
  Right json -> case CA.decode codec json of
    Left err ->
      throwError (error ("could not decode " <> raw <> ": " <> CA.printJsonDecodeError err))
    Right value -> pure value

encoded :: ∀ a. CA.JsonCodec a -> a -> String
encoded codec = stringify <<< CA.encode codec

spec :: Spec Unit
spec = describe "Weather.Units" do
  describe "Kelvin to Celsius" do
    it "puts absolute zero at -273.15" do
      kelvinToCelsius (Kelvin 0.0) `shouldBeAbout` Celsius (-273.15)

    it "puts the freezing and boiling points of water at 0 and 100" do
      kelvinToCelsius (Kelvin 273.15) `shouldBeAbout` Celsius 0.0
      kelvinToCelsius (Kelvin 373.15) `shouldBeAbout` Celsius 100.0

    it "converts an observed reading" do
      kelvinToCelsius (Kelvin 298.28) `shouldBeAbout` Celsius 25.13

    it "round-trips back to Kelvin" do
      quickCheck do
        degrees <- choose 180.0 340.0
        let there = kelvinToCelsius (Kelvin degrees)
        pure $ close degrees (unwrap (celsiusToKelvin there))
          <?> (show (Kelvin degrees) <> " came back as " <> show (celsiusToKelvin there))

  describe "Kelvin to Fahrenheit" do
    it "puts absolute zero at -459.67" do
      kelvinToFahrenheit (Kelvin 0.0) `shouldBeAbout` Fahrenheit (-459.67)

    it "puts the freezing and boiling points of water at 32 and 212" do
      kelvinToFahrenheit (Kelvin 273.15) `shouldBeAbout` Fahrenheit 32.0
      kelvinToFahrenheit (Kelvin 373.15) `shouldBeAbout` Fahrenheit 212.0

    it "converts an observed reading" do
      kelvinToFahrenheit (Kelvin 298.28) `shouldBeAbout` Fahrenheit 77.234

    it "round-trips back to Kelvin" do
      quickCheck do
        degrees <- choose 180.0 340.0
        let there = kelvinToFahrenheit (Kelvin degrees)
        pure $ close degrees (unwrap (fahrenheitToKelvin there))
          <?> (show (Kelvin degrees) <> " came back as " <> show (fahrenheitToKelvin there))

  describe "Celsius and Fahrenheit" do
    it "agree at -40, where the scales cross" do
      celsiusToFahrenheit (Celsius (-40.0)) `shouldBeAbout` Fahrenheit (-40.0)
      fahrenheitToCelsius (Fahrenheit (-40.0)) `shouldBeAbout` Celsius (-40.0)

    it "scale a degree Celsius to 1.8 degrees Fahrenheit" do
      celsiusToFahrenheit (Celsius 1.0) `shouldBeAbout` Fahrenheit 33.8
      fahrenheitToCelsius (Fahrenheit 33.8) `shouldBeAbout` Celsius 1.0

    it "round-trip in both directions" do
      quickCheck do
        degrees <- choose (-100.0) 100.0
        pure $ close degrees (unwrap (fahrenheitToCelsius (celsiusToFahrenheit (Celsius degrees))))
          <?> ("Celsius " <> show degrees <> " did not survive the round trip")
      quickCheck do
        degrees <- choose (-100.0) 100.0
        pure $ close degrees (unwrap (celsiusToFahrenheit (fahrenheitToCelsius (Fahrenheit degrees))))
          <?> ("Fahrenheit " <> show degrees <> " did not survive the round trip")

    it "agrees with going via Kelvin" do
      quickCheck do
        degrees <- choose 180.0 340.0
        let direct = kelvinToFahrenheit (Kelvin degrees)
        let viaCelsius = celsiusToFahrenheit (kelvinToCelsius (Kelvin degrees))
        pure $ close (unwrap direct) (unwrap viaCelsius)
          <?> (show direct <> " ≠ " <> show viaCelsius)

  describe "Meters to Feet" do
    it "uses the exact 0.3048 meter foot" do
      metersToFeet (Meters 0.3048) `shouldBeAbout` Feet 1.0
      feetToMeters (Feet 1.0) `shouldBeAbout` Meters 0.3048

    it "leaves zero alone" do
      metersToFeet (Meters 0.0) `shouldBeAbout` Feet 0.0

    it "converts the visibility ceiling OpenWeather reports" do
      metersToFeet (Meters 10000.0) `shouldBeAbout` Feet 32808.398950131233

    it "round-trips in both directions" do
      quickCheck do
        length <- choose 0.0 10000.0
        pure $ close length (unwrap (feetToMeters (metersToFeet (Meters length))))
          <?> ("Meters " <> show length <> " did not survive the round trip")
      quickCheck do
        length <- choose 0.0 30000.0
        pure $ close length (unwrap (metersToFeet (feetToMeters (Feet length))))
          <?> ("Feet " <> show length <> " did not survive the round trip")

  describe "Show" do
    it "labels a reading with its unit" do
      show (Kelvin 298.28) `shouldEqual` "298.28K"
      show (Celsius 25.13) `shouldEqual` "25.13°C"
      show (Fahrenheit 77.234) `shouldEqual` "77.234°F"
      show (Meters 10000.0) `shouldEqual` "10000.0m"
      show (Feet 1.0) `shouldEqual` "1.0ft"

  describe "display" do
    it "rounds the dust a conversion leaves behind" do
      display (kelvinToCelsius (Kelvin 301.33)) `shouldEqual` "28.2°C"
      display (Celsius 28.180000000000007) `shouldEqual` "28.2°C"

    it "keeps one decimal place even when it is a zero" do
      display (Celsius 25.0) `shouldEqual` "25.0°C"
      display (Kelvin 273.15) `shouldEqual` "273.2K"

    it "rounds a half upwards, the way JavaScript's Math.round does" do
      display (Celsius 0.25) `shouldEqual` "0.3°C"
      display (Celsius (-0.25)) `shouldEqual` "-0.2°C"

    it "prints a reading just below zero as zero, not negative zero" do
      display (Celsius (-0.04)) `shouldEqual` "0.0°C"

    it "carries the unit of whatever it is given" do
      display (kelvinToFahrenheit (Kelvin 301.33)) `shouldEqual` "82.7°F"
      display (metersToFeet (Meters 10000.0)) `shouldEqual` "32808.4ft"
      display (Meters 10000.0) `shouldEqual` "10000.0m"

  describe "kelvin" do
    it "decodes a bare JSON number" do
      decoded <- decode kelvin "298.28"
      decoded `shouldEqual` Kelvin 298.28

    it "encodes back to the number it decoded" do
      encoded kelvin (Kelvin 298.28) `shouldEqual` "298.28"

  describe "posixSeconds" do
    it "reads a timestamp as seconds rather than milliseconds" do
      observed <- decode posixSeconds "1787322588"
      -- Taken as milliseconds this lands in 1970, so the year carries the
      -- assertion. UTC because that is the zone a Unix timestamp counts from.
      let utc = Instant.toZonedDateTimeISO "UTC" observed
      ZonedDateTime.getYear utc `shouldEqual` 2026
      ZonedDateTime.getMonth utc `shouldEqual` 8
      ZonedDateTime.getDay utc `shouldEqual` 21
      ZonedDateTime.getHour utc `shouldEqual` 14
      ZonedDateTime.getMinute utc `shouldEqual` 29
      ZonedDateTime.getSecond utc `shouldEqual` 48

    it "encodes back to the timestamp it decoded" do
      observed <- decode posixSeconds "1787322588"
      encoded posixSeconds observed `shouldEqual` "1787322588"

    it "reads the epoch" do
      epoch <- decode posixSeconds "0"
      ZonedDateTime.getYear (Instant.toZonedDateTimeISO "UTC" epoch)
        `shouldEqual` 1970
      encoded posixSeconds epoch `shouldEqual` "0"

  describe "secondsOffset" do
    it "reads a negative offset, which is how the Americas report" do
      offset <- decode secondsOffset "-14400"
      offset `shouldEqual` Seconds (-14400.0)

    it "reads UTC as no offset at all" do
      offset <- decode secondsOffset "0"
      offset `shouldEqual` Seconds 0.0

    it "encodes back to the offset it decoded" do
      offset <- decode secondsOffset "-14400"
      encoded secondsOffset offset `shouldEqual` "-14400"
