-- | How a request names the stations it wants reports for.
module Aviation.Station
  ( IcaoId
  , StateCode
  , StationQuery(..)
  , icaoId
  , mkIcaoId
  , mkStateCode
  , stateCode
  ) where

import Prelude

import Data.Array.NonEmpty (NonEmptyArray)
import Data.CodePoint.Unicode (isAlphaNum, isAlpha)
import Data.Filterable (maybeBool)
import Data.Maybe (Maybe)
import Data.String as String
import Data.Array as Array
import Data.String.CodePoints (CodePoint, toCodePointArray)
import Geo.BoundingBox (BoundingBox)

-- | A four-character station identifier, as ICAO assigns them.
-- |
-- | Construct with `mkIcaoId`; the constructor is not exported, so a
-- | malformed identifier cannot be built. This matters more than it looks:
-- | AviationWeather answers an identifier it does not recognize with `204 No
-- | Content` rather than an error, so an identifier that is merely the wrong
-- | length comes back as "this station has no reports" unless it is rejected
-- | before the request is made.
newtype IcaoId = IcaoId String

derive newtype instance Eq IcaoId
derive newtype instance Ord IcaoId

instance Show IcaoId where
  show (IcaoId identifier) = "(IcaoId " <> show identifier <> ")"

-- | Returns `Nothing` unless the identifier is four alphanumeric characters.
-- | Digits are allowed — `K0R4` is a real station — and lowercase input is
-- | accepted, since the API is not case-sensitive about it.
-- |
-- | Three-letter FAA identifiers are *not* accepted: the API returns no
-- | content for them, so accepting one would only defer the failure.
mkIcaoId :: String -> Maybe IcaoId
mkIcaoId = map IcaoId <<< maybeBool wellFormed <<< normalize
  where
  normalize = String.toUpper <<< String.trim

  wellFormed identifier =
    String.length identifier == 4
      && all' isAlphaNum identifier

icaoId :: IcaoId -> String
icaoId (IcaoId identifier) = identifier

-- | A two-letter state or province abbreviation, which the API accepts in
-- | place of a station list when prefixed with `@`.
newtype StateCode = StateCode String

derive newtype instance Eq StateCode
derive newtype instance Ord StateCode

instance Show StateCode where
  show (StateCode code) = "(StateCode " <> show code <> ")"

mkStateCode :: String -> Maybe StateCode
mkStateCode = map StateCode <<< maybeBool wellFormed <<< normalize
  where
  normalize = String.toUpper <<< String.trim

  wellFormed code = String.length code == 2 && all' isAlpha code

stateCode :: StateCode -> String
stateCode (StateCode code) = code

-- | The API requires station identifiers *or* a bounding box, and treats
-- | neither as an error. Making the choice a sum type rather than a pair of
-- | optional parameters means a request with neither cannot be expressed.
data StationQuery
  = Stations (NonEmptyArray IcaoId)
  | InState StateCode
  | Within BoundingBox

derive instance Eq StationQuery

all' :: (CodePoint -> Boolean) -> String -> Boolean
-- | `Data.String` has no `all`, and the identifiers are short enough that
-- | going through an array of code points costs nothing.
all' predicate = Array.all predicate <<< toCodePointArray
