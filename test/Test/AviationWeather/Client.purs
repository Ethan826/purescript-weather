-- | The client end to end, against a stub adapter rather than the network.
-- |
-- | These are the cases that used to be reachable only by the contract check:
-- | how a 204 is turned into an empty result, what actually goes on the wire,
-- | and what is written to the log.
module Test.AviationWeather.Client
  ( spec
  ) where

import Prelude

import App.Http (HttpError(..))
import App.Log (logLevelToString)
import AviationWeather (getMetars, getTafs)
import Aviation.Station (IcaoId, StationQuery(..), mkIcaoId)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..), isLeft)

import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Control.Monad.Error.Class (throwError)
import Effect.Aff (Aff)
import Effect.Exception (error)
import Test.AviationWeather.Fixtures as Fixtures
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Test.Stub (notFound, ok, runStub, status)

krdu :: Aff IcaoId
krdu = maybe (throwError (error "KRDU is not a valid identifier")) pure (mkIcaoId "KRDU")

forStation :: IcaoId -> StationQuery
forStation = Stations <<< NonEmptyArray.singleton

spec :: Spec Unit
spec = describe "AviationWeather" do
  describe "getMetars" do
    it "decodes the observations the API returns" do
      station <- krdu
      run <- runStub [ ok Fixtures.observed ]
        (getMetars { query: forStation station, hours: Just 2.0 })
      case run.result of
        Left err -> fail ("expected observations, got " <> show err)
        Right reports -> (_.raw <$> Array.head reports) `shouldSatisfy` (_ /= Nothing)

    it "asks for JSON, at the endpoint, for the station given" do
      station <- krdu
      run <- runStub [ ok Fixtures.observed ]
        (getMetars { query: forStation station, hours: Just 2.0 })
      run.requested `shouldEqual`
        [ "https://aviation.test/api/data/metar?ids=KRDU&hours=2&format=json" ]

    it "turns a 204 into no observations rather than into an error" do
      -- The API answers an unknown station this way. Nothing above here should
      -- have to know that it is not simply an empty array.
      station <- krdu
      run <- runStub [ notFound ]
        (getMetars { query: forStation station, hours: Nothing })
      run.result `shouldEqual` Right []

    it "reports a rejected request as its status, not as a decode failure" do
      station <- krdu
      run <- runStub [ status 400 Fixtures.errorBody ]
        (getMetars { query: forStation station, hours: Nothing })
      run.result `shouldEqual` Left (RequestFailed 400 Fixtures.errorBody)

    it "reports a body that is not JSON as malformed" do
      -- What the endpoint returns if format=json is ever dropped: a 200
      -- carrying the raw text report.
      station <- krdu
      run <- runStub [ ok "KRDU 212212Z 12008KT 10SM SCT016 25/22 A3002" ]
        (getMetars { query: forStation station, hours: Nothing })
      case run.result of
        Left (MalformedJson _) -> pure unit
        other -> fail ("expected MalformedJson, got " <> show other)

    it "makes exactly one request" do
      station <- krdu
      run <- runStub [ ok Fixtures.observed ]
        (getMetars { query: forStation station, hours: Nothing })
      Array.length run.requested `shouldEqual` 1

  describe "getTafs" do
    it "decodes the forecasts the API returns" do
      station <- krdu
      run <- runStub [ ok Fixtures.forecast ]
        (getTafs { query: forStation station })
      case run.result of
        Left err -> fail ("expected forecasts, got " <> show err)
        Right forecasts -> Array.length forecasts `shouldEqual` 1

    it "asks the taf endpoint rather than the metar one" do
      station <- krdu
      run <- runStub [ ok Fixtures.forecast ] (getTafs { query: forStation station })
      run.requested `shouldEqual`
        [ "https://aviation.test/api/data/taf?ids=KRDU&format=json" ]

    it "turns a 204 into no forecasts" do
      station <- krdu
      run <- runStub [ notFound ] (getTafs { query: forStation station })
      run.result `shouldEqual` Right []

  describe "what reaches the log" do
    it "records the station it asked about" do
      station <- krdu
      run <- runStub [ ok Fixtures.observed ]
        (getMetars { query: forStation station, hours: Nothing })
      (_.message <$> run.logged) `shouldSatisfy` Array.elem "requesting observations"

    it "warns when the request failed" do
      station <- krdu
      run <- runStub [ status 400 Fixtures.errorBody ]
        (getMetars { query: forStation station, hours: Nothing })
      (logLevelToString <<< _.level <$> run.logged) `shouldSatisfy` Array.elem "warn"

    it "does not warn when the request succeeded" do
      station <- krdu
      run <- runStub [ ok Fixtures.observed ]
        (getMetars { query: forStation station, hours: Nothing })
      (logLevelToString <<< _.level <$> run.logged)
        `shouldSatisfy` (not <<< Array.elem "warn")

    it "keeps the URL out of the logged message" do
      -- It carries an API key on the other client, and the habit is worth
      -- holding to on both.
      station <- krdu
      run <- runStub [ ok Fixtures.observed ]
        (getMetars { query: forStation station, hours: Nothing })
      (_.message <$> run.logged) `shouldSatisfy`
        Array.all (not <<< String.contains (String.Pattern "aviation.test"))

  describe "when the stub runs dry" do
    it "fails rather than inventing a response" do
      -- Guards the tests themselves: a client that made an unexpected extra
      -- request would otherwise be served silently.
      station <- krdu
      run <- runStub [] (getMetars { query: forStation station, hours: Nothing })
      run.result `shouldSatisfy` isLeft
