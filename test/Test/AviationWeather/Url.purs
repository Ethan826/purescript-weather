module Test.AviationWeather.Url
  ( spec
  ) where

import Prelude

import Aviation.Station (IcaoId, StateCode, StationQuery(..), mkIcaoId, mkStateCode)
import AviationWeather.Url (metarUrl, tafUrl)
import Control.Monad.Error.Class (throwError)
import Control.Monad.Reader (runReaderT)
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Effect.Aff (Aff)
import Effect.Exception (error)
import Geo.BoundingBox (BoundingBox, mkBoundingBox)
import Geo.Coordinates (Coordinates, mkCoordinates)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

-- | Exactly the row the URL builders ask for. There is no logger here, and no
-- | need for one: the signatures say they do not log, and the compiler agrees.
config :: { aviationWeatherBaseUrl :: String }
config = { aviationWeatherBaseUrl: "https://example.test/api/data" }

station :: String -> Aff IcaoId
station raw =
  maybe (throwError (error ("invalid test station: " <> raw))) pure (mkIcaoId raw)

state :: String -> Aff StateCode
state raw =
  maybe (throwError (error ("invalid test state: " <> raw))) pure (mkStateCode raw)

coordinates :: { lat :: Number, long :: Number } -> Aff Coordinates
coordinates candidate =
  maybe (throwError (error "invalid test coordinate")) pure (mkCoordinates candidate)

box :: Aff BoundingBox
box = do
  southWest <- coordinates { lat: 40.0, long: -90.0 }
  northEast <- coordinates { lat: 45.0, long: -85.0 }
  maybe (throwError (error "invalid test bounding box")) pure
    (mkBoundingBox { southWest, northEast })

spec :: Spec Unit
spec = describe "AviationWeather.Url" do
  describe "metarUrl" do
    it "names the endpoint and asks for JSON" do
      -- format defaults to `raw` on this API, which answers with plain text.
      -- Leaving it off would yield a 200 that no codec can read.
      krdu <- station "KRDU"
      url <- runReaderT
        (metarUrl { query: Stations (NonEmptyArray.singleton krdu), hours: Nothing })
        config
      url `shouldEqual` "https://example.test/api/data/metar?ids=KRDU&format=json"

    it "sends the search window when it is given one" do
      krdu <- station "KRDU"
      url <- runReaderT
        (metarUrl { query: Stations (NonEmptyArray.singleton krdu), hours: Just 2.0 })
        config
      url `shouldEqual`
        "https://example.test/api/data/metar?ids=KRDU&hours=2&format=json"

    it "joins several stations with commas" do
      krdu <- station "KRDU"
      kord <- station "KORD"
      kbos <- station "KBOS"
      url <- runReaderT
        ( metarUrl
            { query: Stations (NonEmptyArray.cons' krdu [ kord, kbos ])
            , hours: Nothing
            }
        )
        config
      url `shouldSatisfy` String.contains (String.Pattern "ids=KRDU,KORD,KBOS")

    it "prefixes a state with @" do
      nc <- state "NC"
      url <- runReaderT (metarUrl { query: InState nc, hours: Nothing }) config
      url `shouldSatisfy` String.contains (String.Pattern "ids=@NC")

    it "sends a bounding box south-west corner first" do
      within <- box
      url <- runReaderT (metarUrl { query: Within within, hours: Nothing }) config
      url `shouldSatisfy` String.contains (String.Pattern "bbox=40,-90,45,-85")

  describe "tafUrl" do
    it "names the endpoint and asks for JSON" do
      krdu <- station "KRDU"
      url <- runReaderT
        (tafUrl { query: Stations (NonEmptyArray.singleton krdu) })
        config
      url `shouldEqual` "https://example.test/api/data/taf?ids=KRDU&format=json"

  describe "the base URL" do
    it "tolerates a trailing slash" do
      krdu <- station "KRDU"
      url <- runReaderT
        (tafUrl { query: Stations (NonEmptyArray.singleton krdu) })
        { aviationWeatherBaseUrl: "https://example.test/api/data/" }
      url `shouldEqual` "https://example.test/api/data/taf?ids=KRDU&format=json"
