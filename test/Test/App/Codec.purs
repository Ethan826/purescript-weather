module Test.App.Codec
  ( spec
  ) where

import Prelude

import App.Codec (nullable, present, timestamp)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Parser (jsonParser)
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Record as CAR
import Data.Date (day, month, year)
import Data.DateTime (date, time)
import Data.Either (Either(..), isLeft)
import Data.Enum (fromEnum)
import Data.Maybe (Maybe(..))
import Data.Time (hour, millisecond, minute, second)
import Effect.Aff (Aff)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)

-- | A record with one field of each kind the API mixes.
type Wire = { value :: Maybe Int }

wireCodec :: JsonCodec Wire
wireCodec = CA.prismaticCodec "Wire" (Just <<< fromWire) toWire inner
  where
  inner = CAR.object "Wire" { value: nullable CA.int }
  fromWire wire = { value: present wire.value }
  toWire wire = { value: Just wire.value }

decode :: ∀ a. JsonCodec a -> String -> Aff (Either String a)
decode codec raw = case jsonParser raw of
  Left err -> pure (Left ("could not parse: " <> err))
  Right json -> pure case CA.decode codec json of
    Left err -> Left (CA.printJsonDecodeError err)
    Right value -> Right value

spec :: Spec Unit
spec = describe "App.Codec" do
  describe "nullable" do
    it "reads a value that is present" do
      decoded <- decode wireCodec """{"value":7}"""
      decoded `shouldEqual` Right { value: Just 7 }

    it "reads an explicitly null value as absent" do
      -- This is the case CAR.optional alone does not cover: it hands the null
      -- to the inner codec, which rejects it.
      decoded <- decode wireCodec """{"value":null}"""
      decoded `shouldEqual` Right { value: Nothing }

    it "reads a missing key as absent" do
      decoded <- decode wireCodec """{}"""
      decoded `shouldEqual` Right { value: Nothing }

    it "still rejects a value of the wrong type" do
      decoded <- decode wireCodec """{"value":"seven"}"""
      decoded `shouldSatisfy` isLeft

    it "writes an explicit null when encoding nothing" do
      -- Both ways of saying "no value" collapse to one on the way out. Which
      -- one hardly matters, since each decodes back to Nothing, but a
      -- re-encoded METAR does carry keys the original omitted.
      stringify (CA.encode wireCodec { value: Nothing })
        `shouldEqual` """{"value":null}"""

    it "writes the value when encoding something" do
      stringify (CA.encode wireCodec { value: Just 7 })
        `shouldEqual` """{"value":7}"""

  describe "timestamp" do
    it "reads the form the API actually sends" do
      decoded <- decode timestamp """"2026-08-21T22:16:04.720Z""""
      case decoded of
        Left err -> fail ("expected a timestamp, got " <> err)
        Right moment -> do
          fromEnum (year (date moment)) `shouldEqual` 2026
          fromEnum (month (date moment)) `shouldEqual` 8
          fromEnum (day (date moment)) `shouldEqual` 21
          fromEnum (hour (time moment)) `shouldEqual` 22
          fromEnum (minute (time moment)) `shouldEqual` 16
          fromEnum (second (time moment)) `shouldEqual` 4
          fromEnum (millisecond (time moment)) `shouldEqual` 720

    it "reads the form the OpenAPI document describes" do
      -- The document says `yyyy-mm-dd hh:mm:ss.sssZ`, with a space. The API
      -- sends a T. Both are accepted rather than betting on which is current.
      spaced <- decode timestamp """"2026-08-21 22:16:04.720Z""""
      tee <- decode timestamp """"2026-08-21T22:16:04.720Z""""
      spaced `shouldEqual` tee

    it "rejects text that is not a timestamp" do
      decoded <- decode timestamp """"yesterday""""
      decoded `shouldSatisfy` isLeft

    it "rejects a timestamp with no milliseconds" do
      decoded <- decode timestamp """"2026-08-21T22:16:04Z""""
      decoded `shouldSatisfy` isLeft

    it "round-trips through the form the API sends" do
      case jsonParser """"2026-08-21T22:16:04.720Z"""" of
        Left err -> fail ("could not parse: " <> err)
        Right json -> case CA.decode timestamp json of
          Left err -> fail ("could not decode: " <> CA.printJsonDecodeError err)
          Right moment ->
            stringify (CA.encode timestamp moment)
              `shouldEqual` """"2026-08-21T22:16:04.720Z""""
