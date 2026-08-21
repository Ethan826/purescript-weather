module Geo.Coordinates
  ( Coordinates
  , mkCoordinates
  , lat
  , long
  ) where

import Prelude

import Data.Filterable (maybeBool)
import Data.Maybe (Maybe)

-- | A latitude/longitude pair that is known to be within range. Construct with
-- | `mkCoordinates`; the constructor is not exported so an out-of-range value
-- | cannot be built.
newtype Coordinates = Coordinates
  { lat :: Number
  , long :: Number
  }

derive newtype instance Eq Coordinates

instance Show Coordinates where
  show (Coordinates coordinates) = "(Coordinates " <> show coordinates <> ")"

-- | Returns `Nothing` unless the latitude is within ±90 and the longitude
-- | within ±180. `NaN` fails both checks and is rejected.
mkCoordinates :: { lat :: Number, long :: Number } -> Maybe Coordinates
mkCoordinates = map Coordinates <<< maybeBool inRange
  where
  inRange coordinates =
    within 90.0 coordinates.lat && within 180.0 coordinates.long

  within bound n = negate bound <= n && n <= bound

lat :: Coordinates -> Number
lat (Coordinates coordinates) = coordinates.lat

long :: Coordinates -> Number
long (Coordinates coordinates) = coordinates.long
