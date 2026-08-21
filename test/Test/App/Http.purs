module Test.App.Http
  ( spec
  ) where

import Prelude

import App.Http (HttpError(..), interpretJson, printHttpError)
import Data.Codec.Argonaut (JsonCodec)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Record as CAR
import Data.Either (Either(..))
import Data.String as String
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)

type Payload = { name :: String }

payloadCodec :: JsonCodec Payload
payloadCodec = CAR.object "Payload" { name: CA.string }

interpret :: Int -> String -> Either HttpError Payload
interpret = interpretJson payloadCodec

spec :: Spec Unit
spec = describe "App.Http.interpretJson" do
  describe "failing responses" do
    it "reports the status without consulting the codec" do
      -- The body is HTML. Were the codec to run first this would surface as
      -- MalformedJson, hiding the status the API actually returned.
      interpret 502 "<html>gateway</html>"
        `shouldEqual` Left (RequestFailed 502 "<html>gateway</html>")

    it "reports an error body as its status rather than as a decode failure" do
      let body = """{"status":"error","error":"Must specify station IDs"}"""
      interpret 400 body `shouldEqual` Left (RequestFailed 400 body)

  describe "the success range" do
    it "treats 299 as a success" do
      interpret 299 """{"name":"KRDU"}""" `shouldEqual` Right { name: "KRDU" }

    it "treats 199 as a failure" do
      interpret 199 """{"name":"KRDU"}"""
        `shouldEqual` Left (RequestFailed 199 """{"name":"KRDU"}""")

    it "treats 300 as a failure" do
      interpret 300 """{"name":"KRDU"}"""
        `shouldEqual` Left (RequestFailed 300 """{"name":"KRDU"}""")

  describe "a success with no body" do
    it "reports 204 as an empty body rather than as malformed JSON" do
      -- AviationWeather answers an unknown station this way. Calling it
      -- malformed would say the server misbehaved, which it did not.
      interpret 204 "" `shouldEqual` Left (EmptyBody 204)

    it "treats a body of only whitespace the same way" do
      interpret 200 "\n" `shouldEqual` Left (EmptyBody 200)

  describe "successful responses" do
    it "decodes a payload" do
      interpret 200 """{"name":"KRDU"}""" `shouldEqual` Right { name: "KRDU" }

    it "distinguishes malformed JSON from an unexpected payload" do
      case interpret 200 "not json at all" of
        Left (MalformedJson _) -> pure unit
        other -> fail ("expected MalformedJson, got " <> show other)

      case interpret 200 """{"nome":"KRDU"}""" of
        Left (UnexpectedPayload _) -> pure unit
        other -> fail ("expected UnexpectedPayload, got " <> show other)

  describe "printHttpError" do
    it "names the API that failed" do
      -- An application talking to more than one wants to know which returned
      -- the status, since the same status means different things.
      printHttpError "AviationWeather" (RequestFailed 400 "bad")
        `shouldEqual` "AviationWeather returned 400: bad"

    it "says plainly that a response carried no body" do
      printHttpError "AviationWeather" (EmptyBody 204)
        `shouldEqual` "AviationWeather returned 204 with no body"

    it "names the API in a decode failure too" do
      case interpret 200 """{"nome":"KRDU"}""" of
        Left err ->
          printHttpError "OpenWeather" err
            `shouldSatisfy` String.contains (String.Pattern "OpenWeather")
        Right _ -> fail "expected a decode failure"
