-- | The monad the application runs in, and the adapters that make its
-- | capabilities real.
module App.Monad
  ( AppM
  , runApp
  ) where

import Prelude

import App.Env (Env)
import App.Http (class MonadHttp, fetchResponse)
import Control.Monad.Reader (class MonadAsk, ReaderT, runReaderT)
import Effect.Aff (Aff)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (class MonadEffect)

-- | A newtype rather than a synonym so the application's own instances have
-- | somewhere to live. `MonadHttp` is the one that matters: it is where the
-- | network is attached, and swapping it is what lets the same code run
-- | against canned responses in a test.
newtype AppM a = AppM (ReaderT Env Aff a)

derive newtype instance Functor AppM
derive newtype instance Apply AppM
derive newtype instance Applicative AppM
derive newtype instance Bind AppM
derive newtype instance Monad AppM
derive newtype instance MonadEffect AppM
derive newtype instance MonadAff AppM
derive newtype instance MonadAsk Env AppM

instance MonadHttp AppM where
  get = liftAff <<< fetchResponse

runApp :: ∀ a. Env -> AppM a -> Aff a
runApp env (AppM action) = runReaderT action env
