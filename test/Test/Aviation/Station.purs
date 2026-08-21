module Test.Aviation.Station
  ( spec
  ) where

import Prelude

import Aviation.Station (icaoId, mkIcaoId, mkStateCode, stateCode)
import Data.Maybe (Maybe(..), isNothing)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)

spec :: Spec Unit
spec = describe "Aviation.Station" do
  describe "mkIcaoId" do
    it "accepts a four-letter identifier" do
      (icaoId <$> mkIcaoId "KRDU") `shouldEqual` Just "KRDU"

    it "accepts digits, which real identifiers contain" do
      (icaoId <$> mkIcaoId "K0R4") `shouldEqual` Just "K0R4"

    it "upper-cases what it is given" do
      (icaoId <$> mkIcaoId "krdu") `shouldEqual` Just "KRDU"

    it "trims surrounding space" do
      (icaoId <$> mkIcaoId " KRDU ") `shouldEqual` Just "KRDU"

    it "rejects a three-letter FAA identifier" do
      -- The API answers these with 204 No Content, so accepting one would
      -- only turn a rejected identifier into an empty result.
      mkIcaoId "RDU" `shouldSatisfy` isNothing

    it "rejects anything that is not four characters" do
      mkIcaoId "" `shouldSatisfy` isNothing
      mkIcaoId "KR" `shouldSatisfy` isNothing
      mkIcaoId "KRDUX" `shouldSatisfy` isNothing

    it "rejects punctuation, which would otherwise reach the query string" do
      mkIcaoId "KR,U" `shouldSatisfy` isNothing
      mkIcaoId "K&DU" `shouldSatisfy` isNothing
      mkIcaoId "@NCC" `shouldSatisfy` isNothing

  describe "mkStateCode" do
    it "accepts a two-letter abbreviation" do
      (stateCode <$> mkStateCode "NC") `shouldEqual` Just "NC"

    it "upper-cases what it is given" do
      (stateCode <$> mkStateCode "nc") `shouldEqual` Just "NC"

    it "rejects anything that is not two letters" do
      mkStateCode "N" `shouldSatisfy` isNothing
      mkStateCode "NCC" `shouldSatisfy` isNothing
      mkStateCode "N1" `shouldSatisfy` isNothing

  describe "the identifier it hands back" do
    it "shows itself as more than a bare string" do
      case mkIcaoId "KRDU" of
        Nothing -> fail "expected KRDU to be a valid identifier"
        Just identifier -> show identifier `shouldEqual` "(IcaoId \"KRDU\")"
