module Test.App.Log
  ( spec
  ) where

import Prelude

import App.Log (atLeast, logLevelFromString, logLevelToString)
import App.Log as Log
import Control.Logger (Logger(..))
import Control.Monad.Reader (runReaderT)
import Data.Log.Level (LogLevel(..))
import Data.Log.Message (Message)
import Data.Log.Tag (empty, tag)
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

-- | Runs an action against a logger that records rather than prints, and
-- | returns what it saw. Possible because the logger is a value in the
-- | environment rather than a fixed effect.
capture :: ∀ a. (Logger _ Message -> Aff a) -> Aff (Array Message)
capture action = do
  recorded <- liftEffect (Ref.new [])
  _ <- action (Logger \message -> Ref.modify_ (_ <> [ message ]) recorded)
  liftEffect (Ref.read recorded)

spec :: Spec Unit
spec = describe "App.Log" do
  describe "the Logging row" do
    it "logs through whatever logger the environment carries" do
      messages <- capture \logger ->
        runReaderT (Log.warn (tag "status" "502") "request failed") { logger }
      map _.message messages `shouldEqual` [ "request failed" ]
      map (logLevelToString <<< _.level) messages `shouldEqual` [ "warn" ]

    it "needs nothing in the environment but a logger" do
      -- The record below has exactly one field. That it typechecks is the
      -- assertion: Log.info asks for the Logging row and nothing else.
      messages <- capture \logger ->
        runReaderT (Log.info empty "hello") { logger }
      map _.message messages `shouldEqual` [ "hello" ]

  describe "atLeast" do
    it "keeps messages at or above the minimum" do
      messages <- capture \logger ->
        runReaderT (Log.warn empty "loud" *> Log.error empty "louder")
          { logger: atLeast Warn logger }
      map _.message messages `shouldEqual` [ "loud", "louder" ]

    it "drops messages below the minimum" do
      messages <- capture \logger ->
        runReaderT (Log.debug empty "quiet" *> Log.info empty "also quiet")
          { logger: atLeast Warn logger }
      map _.message messages `shouldEqual` []

  describe "logLevelFromString" do
    it "reads the level names case-insensitively" do
      named "warn" `shouldEqual` Just "warn"
      named "DEBUG" `shouldEqual` Just "debug"
      named "Trace" `shouldEqual` Just "trace"

    it "rejects anything else" do
      named "verbose" `shouldEqual` Nothing
      named "" `shouldEqual` Nothing

    it "round-trips every level through its name" do
      map (logLevelToString >>> named) levels
        `shouldEqual` map (logLevelToString >>> Just) levels
  where
  levels = [ Trace, Debug, Info, Warn, Error ]

named :: String -> Maybe String
named = map logLevelToString <<< logLevelFromString
