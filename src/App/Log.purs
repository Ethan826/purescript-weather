module App.Log
  ( LogFn
  , class LogM
  , LogSink
  , Logging
  , atLeast
  , consoleLogger
  , debug
  , error
  , info
  , logLevelFromString
  , logLevelToString
  , trace
  , warn
  ) where

import Prelude

import Control.Logger (Logger(..), cfilter)
import Control.Logger as Logger
import Control.Monad.Reader (class MonadAsk, asks)
import Data.JSDate (now)
import Data.Log.Formatter.Pretty (prettyFormatter)
import Data.Log.Level (LogLevel(..))
import Data.Log.Message (Message)
import Data.Log.Tag (TagSet)
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Console as Console

-- | Where log messages end up.
-- |
-- | The sink runs in `Effect` rather than `Aff` deliberately: it is the weaker
-- | requirement, and `Control.Logger.hoist` lifts it if an asynchronous sink is
-- | ever needed.
type LogSink = Logger Effect Message

-- | The slice of the environment a function needs in order to log. A signature
-- | carrying this row states that the function logs, and says nothing about
-- | what else it may read.
type Logging r = (logger :: LogSink | r)

-- | The capability of logging: read a sink out of the environment, and run it.
-- | An alias for the pair of constraints, since PureScript has no constraint
-- | synonyms; the single instance means it is implied by its own superclasses.
class (MonadAsk (Record (Logging r)) m, MonadEffect m) <= LogM r m

instance (MonadAsk (Record (Logging r)) m, MonadEffect m) => LogM r m

-- | The shape of a logging action once its level is fixed.
type LogFn m = TagSet -> String -> m Unit

logAt :: ∀ r m. LogM r m => LogLevel -> LogFn m
logAt level tags message = do
  logger <- asks _.logger
  timestamp <- liftEffect now
  liftEffect $ Logger.log logger { level, timestamp, message, tags }

trace :: ∀ r m. LogM r m => LogFn m
trace = logAt Trace

debug :: ∀ r m. LogM r m => LogFn m
debug = logAt Debug

info :: ∀ r m. LogM r m => LogFn m
info = logAt Info

warn :: ∀ r m. LogM r m => LogFn m
warn = logAt Warn

error :: ∀ r m. LogM r m => LogFn m
error = logAt Error

-- | Discards anything below `minimum`. Separate from the sink so that level
-- | filtering can be tested without writing to the console.
atLeast :: LogLevel -> LogSink -> LogSink
atLeast minimum = cfilter \message -> message.level >= minimum

consoleLogger :: LogLevel -> LogSink
consoleLogger minimum =
  atLeast minimum $ Logger \message -> prettyFormatter message >>= Console.log

-- | `LogLevel` has no `Show` instance, and a level's rendered name is wanted
-- | in error messages anyway.
logLevelToString :: LogLevel -> String
logLevelToString = case _ of
  Trace -> "trace"
  Debug -> "debug"
  Info -> "info"
  Warn -> "warn"
  Error -> "error"

logLevelFromString :: String -> Maybe LogLevel
logLevelFromString raw = case String.toLower raw of
  "trace" -> Just Trace
  "debug" -> Just Debug
  "info" -> Just Info
  "warn" -> Just Warn
  "error" -> Just Error
  _ -> Nothing
