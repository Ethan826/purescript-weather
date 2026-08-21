module App.Monad
  ( AppM
  , runApp
  ) where

import App.Env (Env)
import Control.Monad.Reader (ReaderT, runReaderT)
import Effect.Aff (Aff)

type AppM = ReaderT Env Aff

runApp :: forall a. Env -> AppM a -> Aff a
runApp env action = runReaderT action env
