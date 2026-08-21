module Test.Geo.Coordinates
  ( spec
  ) where

import Prelude

import Data.Maybe (Maybe(..), isJust)
import Data.Number (infinity, nan)
import Geo.Coordinates (lat, long, mkCoordinates)
import Test.QuickCheck ((<?>))
import Test.QuickCheck.Gen (choose)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Test.Spec.QuickCheck (quickCheck)

carrboro :: { lat :: Number, long :: Number }
carrboro = { lat: 35.954912914101456, long: -79.09678130376246 }

spec :: Spec Unit
spec = describe "Geo.Coordinates" do
  describe "mkCoordinates" do
    it "accepts a pair inside the range" do
      mkCoordinates carrboro `shouldSatisfy` isJust

    it "accepts the extremes of the range" do
      mkCoordinates { lat: 90.0, long: 180.0 } `shouldSatisfy` isJust
      mkCoordinates { lat: -90.0, long: -180.0 } `shouldSatisfy` isJust

    it "rejects a latitude beyond the poles" do
      mkCoordinates { lat: 90.5, long: 0.0 } `shouldEqual` Nothing
      mkCoordinates { lat: -90.5, long: 0.0 } `shouldEqual` Nothing

    it "rejects a longitude beyond the antimeridian" do
      mkCoordinates { lat: 0.0, long: 180.5 } `shouldEqual` Nothing
      mkCoordinates { lat: 0.0, long: -180.5 } `shouldEqual` Nothing

    it "rejects a latitude that is valid on the wrong axis" do
      mkCoordinates { lat: 120.0, long: 120.0 } `shouldEqual` Nothing

    it "rejects NaN, which fails both comparisons" do
      mkCoordinates { lat: nan, long: 0.0 } `shouldEqual` Nothing
      mkCoordinates { lat: 0.0, long: nan } `shouldEqual` Nothing

    it "rejects infinities" do
      mkCoordinates { lat: infinity, long: 0.0 } `shouldEqual` Nothing
      mkCoordinates { lat: 0.0, long: -infinity } `shouldEqual` Nothing

    it "accepts every in-range pair" do
      quickCheck do
        latitude <- choose (-90.0) 90.0
        longitude <- choose (-180.0) 180.0
        let candidate = { lat: latitude, long: longitude }
        pure $ isJust (mkCoordinates candidate)
          <?> ("rejected in-range pair " <> show candidate)

  describe "accessors" do
    it "return exactly what was given to the constructor" do
      case mkCoordinates carrboro of
        Nothing -> fail "expected carrboro to be a valid coordinate"
        Just coordinates -> do
          lat coordinates `shouldEqual` carrboro.lat
          long coordinates `shouldEqual` carrboro.long

    it "round-trip any in-range pair unchanged" do
      quickCheck do
        latitude <- choose (-90.0) 90.0
        longitude <- choose (-180.0) 180.0
        let candidate = { lat: latitude, long: longitude }
        pure case mkCoordinates candidate of
          Nothing -> false <?> ("rejected " <> show candidate)
          Just coordinates ->
            (lat coordinates == latitude && long coordinates == longitude)
              <?> ("accessors changed " <> show candidate)
