-- | An HTTP adapter that answers from a script instead of from the network.
-- |
-- | This is the other half of `App.Http.MonadHttp`: the application's own
-- | adapter reaches for `fetch`, and this one hands back whatever the test
-- | queued, recording what was asked for and what was logged along the way.
module Test.Stub
  ( Recording
  , StubEnv
  , StubM
  , Transcript
  , notFound
  , ok
  , runStub
  , status
  ) where

import Prelude

import App.Env (AviationWeatherConfig, OpenWeatherEnv)
import App.Http (class MonadHttp, Response)
import App.Log (LogSink, Logging)
import Control.Logger (Logger(..))
import Control.Monad.Reader (class MonadAsk, ReaderT, ask, runReaderT)
import Data.Array as Array
import Data.Log.Message (Message)
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref

-- | What the stub itself keeps: the responses still to hand out, and a record
-- | of what it was asked for.
type Recording r =
  ( queued :: Ref (Array Response)
  , requested :: Ref (Array String)
  , logged :: Ref (Array Message)
  | r
  )

-- | Everything any of the clients reads, plus the recording above, built from
-- | the same row synonyms the application's own environment is built from. One
-- | environment serves both APIs: a function asking for a row it does not need
-- | simply never reads it.
type StubEnv =
  OpenWeatherEnv (AviationWeatherConfig (Recording (Logging ())))

-- | `StubEnv` is exported because the `MonadAsk` instance below names it. An
-- | instance whose types are not all exported cannot be used outside the
-- | module that defines it, and the failure reads as a missing instance rather
-- | than as a missing export.
newtype StubM a = StubM (ReaderT StubEnv Aff a)

derive newtype instance Functor StubM
derive newtype instance Apply StubM
derive newtype instance Applicative StubM
derive newtype instance Bind StubM
derive newtype instance Monad StubM
derive newtype instance MonadEffect StubM
derive newtype instance MonadAff StubM
derive newtype instance MonadAsk StubEnv StubM

-- | Answers with the responses the test queued, in order. Running out is a
-- | failure rather than a default, so a client making an unexpected second
-- | request is caught rather than quietly served.
instance MonadHttp StubM where
  get url = StubM do
    env <- ask
    liftEffect do
      Ref.modify_ (_ <> [ url ]) env.requested
      queued <- Ref.read env.queued
      case Array.uncons queued of
        Nothing -> pure (status 599 "the stub was asked for more responses than it was given")
        Just { head, tail } -> Ref.write tail env.queued $> head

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

-- | Runs an action against the queued responses.
runStub :: ∀ a. Array Response -> StubM a -> Aff (Transcript a)
runStub responses (StubM action) = do
  queued <- liftEffect (Ref.new responses)
  requested <- liftEffect (Ref.new [])
  logged <- liftEffect (Ref.new [])

  result <- runReaderT action
    { openWeatherApiKey: "test-key"
    , openWeatherBaseUrl: "https://weather.test/data/2.5/weather"
    , aviationWeatherBaseUrl: "https://aviation.test/api/data"
    , logger: recordingLogger logged
    , queued
    , requested
    , logged
    }

  { result, requested: _, logged: _ }
    <$> liftEffect (Ref.read requested)
    <*> liftEffect (Ref.read logged)

recordingLogger :: Ref (Array Message) -> LogSink
recordingLogger recorded = Logger \message -> Ref.modify_ (_ <> [ message ]) recorded
