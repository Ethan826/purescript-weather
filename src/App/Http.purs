-- | Fetching JSON over HTTP, in the terms every API in this application
-- | shares: a status to interpret, a body that may not be JSON at all, and a
-- | codec that describes only the success case.
module App.Http
  ( class MonadHttp
  , HttpError(..)
  , Response
  , fetchResponse
  , get
  , getJson
  , interpretJson
  , printHttpError
  ) where

import Prelude

import App.Log (class LogM)
import App.Log as Log
import Data.Argonaut.Parser (jsonParser)
import Data.Bifunctor (lmap)
import Data.Codec.Argonaut (JsonCodec, JsonDecodeError)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.HTTP.Method (Method(..))
import Data.Log.Tag (intTag)
import Data.Show.Generic (genericShow)
import Data.String as String
import Effect.Aff (Aff)
import Fetch (fetch)

-- | A response reduced to the two things anything here reads from it. Headers
-- | and the streaming body are deliberately absent: nothing needs them, and
-- | leaving them out is what keeps a stub response a plain record.
type Response =
  { status :: Int
  , body :: String
  }

-- | The ability to make a GET request.
-- |
-- | This is the seam between the application and the network. `getJson` and
-- | everything above it are written against this class rather than against
-- | `fetch`, so they can be run against canned responses without one.
class Monad m <= MonadHttp m where
  get :: String -> m Response

data HttpError
  = RequestFailed Int String
  | EmptyBody Int
  | MalformedJson String
  | UnexpectedPayload JsonDecodeError

derive instance Eq HttpError
derive instance Generic HttpError _

instance Show HttpError where
  show = genericShow

-- | Renders an error, naming the API it came from. The same status means
-- | different things depending on who returned it, and an application talking
-- | to more than one of them wants to know which one failed.
printHttpError :: String -> HttpError -> String
printHttpError api = case _ of
  RequestFailed status body ->
    api <> " returned " <> show status <> ": " <> body
  EmptyBody status ->
    api <> " returned " <> show status <> " with no body"
  MalformedJson err ->
    api <> " returned invalid JSON: " <> err
  UnexpectedPayload err ->
    "Unexpected " <> api <> " payload: " <> CA.printJsonDecodeError err

-- | Separates error responses from payloads by status *before* the codec runs.
-- | Error bodies carry an entirely different shape to successful ones, so
-- | decoding one would report a decode failure rather than the status the API
-- | actually returned.
-- |
-- | An empty body is its own outcome rather than a malformed one: a `204` says
-- | the request was understood and there is nothing to send back, which is not
-- | the same as a server that returned nothing when it meant to return JSON.
-- | Whether that is an error is the caller's to decide.
interpretJson :: ∀ a. JsonCodec a -> Int -> String -> Either HttpError a
interpretJson codec status body
  | status >= 200 && status < 300 =
      if String.null (String.trim body) then Left (EmptyBody status)
      else do
        json <- lmap MalformedJson (jsonParser body)
        lmap UnexpectedPayload (CA.decode codec json)
  | otherwise = Left (RequestFailed status body)

-- | Issues a GET and decodes the response, logging the outcome.
-- |
-- | The URL is not logged: for some APIs it carries the credentials. Callers
-- | log whatever identifies the request in terms their own domain uses.
getJson
  :: ∀ r m a
   . LogM r m
  => MonadHttp m
  => String
  -> JsonCodec a
  -> String
  -> m (Either HttpError a)
getJson api codec url = do
  { status, body } <- get url

  let result = interpretJson codec status body

  case result of
    Left err -> Log.warn (intTag "status" status) (printHttpError api err)
    Right _ -> Log.debug (intTag "status" status) "decoded response"

  pure result

-- | The one adapter that actually reaches the network. Kept here beside the
-- | class it satisfies, but not itself an instance: the instance belongs with
-- | the monad the application runs in.
fetchResponse :: String -> Aff Response
fetchResponse url = do
  { status, text } <- fetch url
    { method: GET
    , headers: { "Content-Type": "application/json" }
    }
  body <- text
  pure { status, body }
