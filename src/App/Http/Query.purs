module App.Http.Query (appendQuery) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple)
import URI.Extra.QueryPairs as Query
import URI.Query as URIQuery

-- | Appends a query string to a base URL, percent-encoding both halves of
-- | every pair.
-- |
-- | The base is expected to carry no query string of its own; the query
-- | produced here is appended wholesale, so a base ending in `?...` would
-- | yield a URL with two query strings.
appendQuery :: String -> Array (Tuple String String) -> String
appendQuery base pairs = base <> printQuery (query pairs)
  where
  printQuery =
    URIQuery.print <<< Query.print Query.keyFromString Query.valueFromString

  query = Query.QueryPairs <<< map (map Just)
