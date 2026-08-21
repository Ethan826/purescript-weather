module Geo.BoundingBox
  ( BoundingBox
  , mkBoundingBox
  , northEast
  , southWest
  ) where

import Prelude

import Data.Filterable (maybeBool)
import Data.Maybe (Maybe)
import Geo.Coordinates (Coordinates, lat, lon)

-- | Two corners known to be the right way round. Construct with
-- | `mkBoundingBox`; the constructor is not exported, so a box whose corners
-- | are swapped cannot be built.
newtype BoundingBox = BoundingBox
  { southWest :: Coordinates
  , northEast :: Coordinates
  }

derive newtype instance Eq BoundingBox

instance Show BoundingBox where
  show (BoundingBox box) = "(BoundingBox " <> show box <> ")"

-- | Returns `Nothing` unless the south-west corner really is south and west of
-- | the north-east one.
-- |
-- | A box spanning the antimeridian therefore cannot be built, and has to be
-- | issued as two requests. Nothing here would stop the corners being stored in
-- | the wrapped order, but the APIs that take a box do not agree on what such a
-- | box means, so it is not represented.
mkBoundingBox
  :: { southWest :: Coordinates, northEast :: Coordinates }
  -> Maybe BoundingBox
mkBoundingBox = map BoundingBox <<< maybeBool ordered
  where
  ordered box =
    lat box.southWest <= lat box.northEast
      && lon box.southWest <= lon box.northEast

southWest :: BoundingBox -> Coordinates
southWest (BoundingBox box) = box.southWest

northEast :: BoundingBox -> Coordinates
northEast (BoundingBox box) = box.northEast
