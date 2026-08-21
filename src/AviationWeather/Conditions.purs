-- | Fields whose wire type is a choice between a number and a string, and
-- | which METARs and TAFs both carry.
module AviationWeather.Conditions
  ( Visibility(..)
  , WindDirection(..)
  , Wind
  , printVisibility
  , printWindDirection
  , visibilityCodec
  , windDirectionCodec
  ) where

import Prelude

import Data.Array as Array
import Data.Codec.Argonaut (JsonCodec, JsonDecodeError(..))
import Data.Codec.Argonaut as CA
import Data.Either (Either(..), hush)
import Data.Generic.Rep (class Generic)
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.Number as Number
import Data.Show.Generic (genericShow)
import Data.String as String
import Data.Traversable (traverse)
import Weather.Units (Knots, StatuteMiles(..))

type Wind =
  { direction :: Maybe WindDirection
  , speed :: Maybe Knots
  , gust :: Maybe Knots
  }

-- | A wind with no settled direction is reported as `VRB` rather than as a
-- | bearing, so the field's wire type is `integer | string`.
data WindDirection
  = Variable
  | FromDegrees Int

derive instance Eq WindDirection
derive instance Generic WindDirection _

instance Show WindDirection where
  show = genericShow

printWindDirection :: WindDirection -> String
printWindDirection = case _ of
  Variable -> "VRB"
  FromDegrees degrees -> show degrees

-- | Calm is reported as `0`, and a full circle as `360`; both are accepted.
windDirectionCodec :: JsonCodec WindDirection
windDirectionCodec = CA.codec' decode encode
  where
  decode json = case hush (CA.decode CA.int json) of
    Just degrees
      | degrees >= 0 && degrees <= 360 -> Right (FromDegrees degrees)
      | otherwise -> Left (Named "WindDirection" (UnexpectedValue json))
    Nothing -> case CA.decode CA.string json of
      Right "VRB" -> Right Variable
      _ -> Left (Named "WindDirection" (UnexpectedValue json))

  encode = case _ of
    Variable -> CA.encode CA.string "VRB"
    FromDegrees degrees -> CA.encode CA.int degrees

-- | Visibility at or beyond the greatest distance an observation reports is
-- | given as `10+` by a METAR and `6+` by a TAF, so the field's wire type is
-- | `number | string`.
data Visibility
  = Exactly StatuteMiles
  | AtLeast StatuteMiles

derive instance Eq Visibility
derive instance Generic Visibility _

instance Show Visibility where
  show = genericShow

printVisibility :: Visibility -> String
printVisibility = case _ of
  Exactly distance -> show distance
  AtLeast distance -> show distance <> " or more"

-- | Fractions are accepted as well as decimals. The JSON has so far always
-- | carried the decimal — a `1/4SM` observation arrives as `0.25` — but the
-- | field is documented only as "number or string", and the raw report the
-- | number was derived from writes it as a fraction, so `1/4` and `1 1/2` are
-- | read rather than rejected.
visibilityCodec :: JsonCodec Visibility
visibilityCodec = CA.codec' decode encode
  where
  decode json = case hush (CA.decode CA.number json) of
    Just distance -> Right (Exactly (StatuteMiles distance))
    Nothing -> case CA.decode CA.string json of
      Right raw -> maybe (Left (Named "Visibility" (UnexpectedValue json))) Right
        (parseVisibility raw)
      Left err -> Left (Named "Visibility" err)

  encode = case _ of
    Exactly distance -> CA.encode CA.number (unwrap distance)
    AtLeast distance -> CA.encode CA.string (show (unwrap distance) <> "+")

parseVisibility :: String -> Maybe Visibility
parseVisibility raw = case String.stripSuffix (String.Pattern "+") trimmed of
  Just bound -> AtLeast <<< StatuteMiles <$> parseMiles bound
  Nothing -> Exactly <<< StatuteMiles <$> parseMiles trimmed
  where
  trimmed = String.trim raw

-- | `10`, `1/4`, or a whole number and a fraction as `1 1/2`.
parseMiles :: String -> Maybe Number
parseMiles raw = case String.split (String.Pattern " ") (String.trim raw) of
  [ single ] -> parseTerm single
  [ whole, fraction ] -> (+) <$> Number.fromString whole <*> parseFraction fraction
  _ -> Nothing
  where
  parseTerm term
    | String.contains (String.Pattern "/") term = parseFraction term
    | otherwise = Number.fromString term

parseFraction :: String -> Maybe Number
parseFraction raw =
  case traverse Int.fromString (String.split (String.Pattern "/") raw) of
    Just parts -> case Array.uncons parts of
      Just { head: numerator, tail: [ denominator ] }
        | denominator /= 0 ->
            Just (Int.toNumber numerator / Int.toNumber denominator)
      _ -> Nothing
    Nothing -> Nothing
