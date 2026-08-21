-- | The client end to end, against a stub adapter rather than the network.
module Test.OpenWeather.Client
  ( spec
  ) where

import Prelude

import App.Http (HttpError(..))
import App.Log (logLevelToString)
import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (maybe)
import Data.String as String
import Effect.Aff (Aff)
import Effect.Exception (error)
import Geo.Coordinates (Coordinates, mkCoordinates)
import OpenWeather (getWeather)
import Test.OpenWeather.Fixtures as Fixtures
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Test.Stub (ok, runStub, status)

carrboro :: Aff Coordinates
carrboro =
  maybe (throwError (error "invalid test coordinate")) pure
    (mkCoordinates { lat: 35.9549, long: -79.0968 })

spec :: Spec Unit
spec = describe "OpenWeather.getWeather" do
  it "decodes the observation the API returns" do
    coordinates <- carrboro
    run <- runStub [ ok Fixtures.observed ] (getWeather coordinates)
    case run.result of
      Left err -> fail ("expected an observation, got " <> show err)
      Right current -> current.cityName `shouldEqual` "Carrboro"

  it "sends the coordinate and the key" do
    coordinates <- carrboro
    run <- runStub [ ok Fixtures.observed ] (getWeather coordinates)
    run.requested `shouldEqual`
      [ "https://weather.test/data/2.5/weather?lat=35.9549&lon=-79.0968&appid=test-key" ]

  it "keeps the API key out of the log" do
    -- The reason getWeather logs the coordinate rather than the URL. Nothing
    -- else checks it, and a stray Log.debug of the URL would leak the key on
    -- every request.
    coordinates <- carrboro
    run <- runStub [ ok Fixtures.observed ] (getWeather coordinates)
    (_.message <$> run.logged) `shouldSatisfy`
      Array.all (not <<< String.contains (String.Pattern "test-key"))

  it "reports an unauthorized response as its status" do
    coordinates <- carrboro
    run <- runStub [ status 401 Fixtures.unauthorized ] (getWeather coordinates)
    run.result `shouldEqual` Left (RequestFailed 401 Fixtures.unauthorized)

  it "warns when the request failed" do
    coordinates <- carrboro
    run <- runStub [ status 401 Fixtures.unauthorized ] (getWeather coordinates)
    (logLevelToString <<< _.level <$> run.logged) `shouldSatisfy` Array.elem "warn"

  it "names OpenWeather in the warning, not the other API" do
    coordinates <- carrboro
    run <- runStub [ status 401 Fixtures.unauthorized ] (getWeather coordinates)
    (_.message <$> run.logged) `shouldSatisfy`
      Array.any (String.contains (String.Pattern "OpenWeather returned 401"))
