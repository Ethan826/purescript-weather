-- | An HTTP client that answers from a script instead of from the network.
-- |
-- | This is the other implementation of `App.Http.HttpClient`: the application
-- | builds one that reaches for `fetch`, and this one hands back whatever the
-- | test queued, recording what was asked for and what was logged along the
-- | way. Being a value rather than an instance is the whole of the trick —
-- | there is no monad to define here, only a record to fill in.
module Test.Stub
  ( Recording
  , StubEnv
  , Transcript
  , notFound
  , ok
  , runStub
  , status
  ) where

import Prelude

import App.Env (AviationWeatherConfig, OpenWeatherEnv)
import App.Http (Http, HttpClient(..), Response)
import App.Log (LogSink, Logging)
import Control.Logger (Logger(..))
import Control.Monad.Reader (ReaderT, runReaderT)
import Data.Array as Array
import Data.Log.Message (Message)
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Test.Clock (stopped)

-- | What the stub itself keeps: the responses still to hand out, and a record
-- | of what it was asked for.
type Recording r =
  ( requested :: Ref (Array String)
  , logged :: Ref (Array Message)
  | r
  )

-- | Everything any of the clients reads, plus the recording above, built from
-- | the same row synonyms the application's own environment is built from. One
-- | environment serves both APIs: a function asking for a row it does not need
-- | simply never reads it.
type StubEnv =
  OpenWeatherEnv (AviationWeatherConfig (Http (Recording (Logging ()))))

-- | What the code under test did, as opposed to what it returned.
type Transcript a =
  { result :: a
  , requested :: Array String
  , logged :: Array Message
  }

ok :: String -> Response
ok = status 200

notFound :: Response
notFound = status 204 ""

status :: Int -> String -> Response
status code body = { status: code, body }

-- | Answers with the responses the test queued, in order. Running out is a
-- | failure rather than a default, so a client making an unexpected second
-- | request is caught rather than quietly served.
stubClient :: Ref (Array Response) -> Ref (Array String) -> HttpClient
stubClient queued requested = HttpClient { get }
  where
  get url = liftEffect do
    Ref.modify_ (_ <> [ url ]) requested
    remaining <- Ref.read queued
    case Array.uncons remaining of
      Nothing ->
        pure (status 599 "the stub was asked for more responses than it was given")
      Just { head, tail } -> Ref.write tail queued $> head

-- | Runs an action against the queued responses.
runStub :: ∀ a. Array Response -> ReaderT StubEnv Aff a -> Aff (Transcript a)
runStub responses action = do
  queued <- liftEffect (Ref.new responses)
  requested <- liftEffect (Ref.new [])
  logged <- liftEffect (Ref.new [])

  result <- runReaderT action
    { openWeatherApiKey: "test-key"
    , openWeatherBaseUrl: "https://weather.test/data/2.5/weather"
    , aviationWeatherBaseUrl: "https://aviation.test/api/data"
    , http: stubClient queued requested
    , clock: stopped
    , logger: recordingLogger logged
    , requested
    , logged
    }

  { result, requested: _, logged: _ }
    <$> liftEffect (Ref.read requested)
    <*> liftEffect (Ref.read logged)

recordingLogger :: Ref (Array Message) -> LogSink
recordingLogger recorded = Logger \message -> Ref.modify_ (_ <> [ message ]) recorded
