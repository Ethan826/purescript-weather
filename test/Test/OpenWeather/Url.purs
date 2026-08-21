module Test.OpenWeather.Url
  ( spec
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Control.Monad.Reader (runReaderT)
import Data.Maybe (maybe)
import Data.String as String
import Effect.Aff (Aff)
import Effect.Exception (error)
import Geo.Coordinates (Coordinates, mkCoordinates)
import OpenWeather.Url (weatherUrl)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

-- | Exactly the row `weatherUrl` asks for. There is no logger here, and no
-- | need for one: the signature says it does not log, and the compiler agrees.
config :: { openWeatherApiKey :: String, openWeatherBaseUrl :: String }
config =
  { openWeatherApiKey: "test-key"
  , openWeatherBaseUrl: "https://example.test/data/2.5/weather"
  }

coordinates :: { lat :: Number, long :: Number } -> Aff Coordinates
coordinates candidate =
  maybe (throwError (error "invalid test coordinate")) pure
    (mkCoordinates candidate)

spec :: Spec Unit
spec = describe "OpenWeather.Url.weatherUrl" do
  it "names the API parameters lat, lon and appid" do
    -- The domain field is `long` but the API parameter is `lon`; a refactor
    -- that "corrects" the spelling would query the wrong place entirely.
    carrboro <- coordinates { lat: 35.9549, long: -79.0968 }
    url <- runReaderT (weatherUrl carrboro) config
    url `shouldEqual`
      "https://example.test/data/2.5/weather?lat=35.9549&lon=-79.0968&appid=test-key"

  it "leaves a negative longitude intact" do
    carrboro <- coordinates { lat: 35.9549, long: -79.0968 }
    url <- runReaderT (weatherUrl carrboro) config
    url `shouldSatisfy` String.contains (String.Pattern "lon=-79.0968")

  it "does not round the coordinate it was given" do
    precise <- coordinates { lat: 35.954912914101456, long: -79.09678130376246 }
    url <- runReaderT (weatherUrl precise) config
    url `shouldSatisfy` String.contains (String.Pattern "lat=35.954912914101456")

  it "assumes the base URL carries no query string of its own" do
    -- Documents a constraint on OPEN_WEATHER_BASE_URL rather than endorsing
    -- the result: a base that already has a query yields two of them.
    carrboro <- coordinates { lat: 35.9549, long: -79.0968 }
    url <- runReaderT (weatherUrl carrboro) configWithQuery
    url `shouldEqual`
      "https://example.test/weather?units=metric?lat=35.9549&lon=-79.0968&appid=test-key"
  where
  configWithQuery = config
    { openWeatherBaseUrl = "https://example.test/weather?units=metric" }
