-- | Fetching METARs and TAFs from the AviationWeather.gov data API.
module AviationWeather
  ( getMetars
  , getTafs
  , printAviationError
  , module App.Http
  ) where

import Prelude

import App.Env (AviationWeatherConfig)
import App.Http (class MonadHttp, HttpError(..))
import Effect.Class (class MonadEffect)
import App.Http as Http
import App.Log (Logging)
import App.Log as Log
import Aviation.Station (StationQuery(..), icaoId, stateCode)
import AviationWeather.Metar (Metar, metarsCodec)
import AviationWeather.Taf (Taf, tafsCodec)
import AviationWeather.Url (metarUrl, printBoundingBox, tafUrl)
import Control.Monad.Reader (class MonadAsk)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Log.Tag (TagSet, intTag, tag)
import Data.Maybe (Maybe)
import Data.String as String

apiName :: String
apiName = "AviationWeather"

printAviationError :: HttpError -> String
printAviationError = Http.printHttpError apiName

-- | The environment a request needs: the API's base URL, and somewhere to log.
type AviationEnv r = Record (AviationWeatherConfig (Logging r))

-- | Observations for the stations asked for, most recent first per station.
-- |
-- | `hours` is how far back to search. The API defaults it to 1.5 hours, which
-- | can miss a station reporting hourly, so passing a couple of hours is the
-- | reliable way to ask for "the current observation".
getMetars
  :: ∀ r m
   . MonadAsk (AviationEnv r) m
  => MonadEffect m
  => MonadHttp m
  => { query :: StationQuery, hours :: Maybe Number }
  -> m (Either HttpError (Array Metar))
getMetars request = do
  url <- metarUrl request

  Log.debug (queryTags request.query) "requesting observations"

  result <- noContentAsEmpty <$> Http.getJson apiName metarsCodec url

  logCount "observations" result

  pure result

-- | Forecasts for the stations asked for.
getTafs
  :: ∀ r m
   . MonadAsk (AviationEnv r) m
  => MonadEffect m
  => MonadHttp m
  => { query :: StationQuery }
  -> m (Either HttpError (Array Taf))
getTafs request = do
  url <- tafUrl request

  Log.debug (queryTags request.query) "requesting forecasts"

  result <- noContentAsEmpty <$> Http.getJson apiName tafsCodec url

  logCount "forecasts" result

  pure result

-- | The API answers a station it holds nothing for with `204 No Content` and
-- | an empty body rather than with an empty array. That is the same outcome as
-- | an array with nothing in it, and callers should not have to know the
-- | difference.
noContentAsEmpty :: ∀ a. Either HttpError (Array a) -> Either HttpError (Array a)
noContentAsEmpty = case _ of
  Left (EmptyBody _) -> Right []
  other -> other

logCount
  :: ∀ r m a
   . MonadAsk (AviationEnv r) m
  => MonadEffect m
  => String
  -> Either HttpError (Array a)
  -> m Unit
logCount subject = case _ of
  Left _ -> pure unit
  Right reports -> Log.debug (intTag "count" (Array.length reports)) ("decoded " <> subject)

-- | What was asked for, in the terms the request used rather than as a URL.
queryTags :: StationQuery -> TagSet
queryTags = case _ of
  Stations stations ->
    tag "ids" (String.joinWith "," (icaoId <$> NonEmptyArray.toArray stations))
  InState code -> tag "state" (stateCode code)
  Within box -> tag "bbox" (printBoundingBox box)
