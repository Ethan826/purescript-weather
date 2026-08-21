module Test.Geo.BoundingBox
  ( spec
  ) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Effect.Aff (Aff)
import Effect.Exception (error)
import Geo.BoundingBox (mkBoundingBox, northEast, southWest)
import Geo.Coordinates (Coordinates, mkCoordinates)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)

coordinates :: { lat :: Number, long :: Number } -> Aff Coordinates
coordinates candidate =
  maybe (throwError (error "invalid test coordinate")) pure (mkCoordinates candidate)

spec :: Spec Unit
spec = describe "Geo.BoundingBox" do
  it "accepts corners the right way round" do
    sw <- coordinates { lat: 40.0, long: -90.0 }
    ne <- coordinates { lat: 45.0, long: -85.0 }
    mkBoundingBox { southWest: sw, northEast: ne } `shouldSatisfy` isJust

  it "accepts a degenerate box of a single point" do
    corner <- coordinates { lat: 40.0, long: -90.0 }
    mkBoundingBox { southWest: corner, northEast: corner } `shouldSatisfy` isJust

  it "rejects corners that are swapped in latitude" do
    sw <- coordinates { lat: 45.0, long: -90.0 }
    ne <- coordinates { lat: 40.0, long: -85.0 }
    mkBoundingBox { southWest: sw, northEast: ne } `shouldSatisfy` isNothing

  it "rejects corners that are swapped in longitude" do
    sw <- coordinates { lat: 40.0, long: -85.0 }
    ne <- coordinates { lat: 45.0, long: -90.0 }
    mkBoundingBox { southWest: sw, northEast: ne } `shouldSatisfy` isNothing

  it "rejects a box spanning the antimeridian" do
    -- Representable as two boxes, but not as one: the APIs that take a box do
    -- not agree on what a wrapped one means.
    sw <- coordinates { lat: 40.0, long: 170.0 }
    ne <- coordinates { lat: 45.0, long: -170.0 }
    mkBoundingBox { southWest: sw, northEast: ne } `shouldSatisfy` isNothing

  it "hands its corners back unchanged" do
    sw <- coordinates { lat: 40.0, long: -90.0 }
    ne <- coordinates { lat: 45.0, long: -85.0 }
    case mkBoundingBox { southWest: sw, northEast: ne } of
      Nothing -> shouldSatisfy unit (const false)
      Just within -> do
        southWest within `shouldEqual` sw
        northEast within `shouldEqual` ne
