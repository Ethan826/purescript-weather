-- | Response bodies used across the OpenWeather specs.
-- |
-- | `observed` is a real response; the others are trimmed or constructed to
-- | exercise cases the API produces but that one observation cannot show.
module Test.OpenWeather.Fixtures
  ( documentedMinimum
  , gatewayHtml
  , notFound
  , observed
  , rainy
  , unauthorized
  ) where

-- | A real response for Carrboro, NC.
observed :: String
observed = """{"coord":{"lon":-79.0968,"lat":35.9549},"weather":[{"id":802,"main":"Clouds","description":"scattered clouds","icon":"03d"}],"base":"stations","main":{"temp":298.28,"feels_like":298.91,"temp_min":297.03,"temp_max":298.93,"pressure":1018,"humidity":79,"sea_level":1018,"grnd_level":1000},"visibility":10000,"wind":{"speed":3.2,"deg":61,"gust":4.62},"clouds":{"all":49},"dt":1787322588,"sys":{"type":2,"id":2005460,"country":"US","sunrise":1787308787,"sunset":1787356779},"timezone":-14400,"id":4459343,"name":"Carrboro","cod":200}"""

-- | Every documented-optional field omitted, and `rain` present. The sample
-- | above has the optional fields and no precipitation, so this is the case
-- | that guards the optionality work.
rainy :: String
rainy = """{"coord":{"lon":-79.0968,"lat":35.9549},"weather":[{"id":501,"main":"Rain","description":"moderate rain","icon":"10n"}],"base":"stations","main":{"temp":291.1,"feels_like":291.5,"pressure":1009,"humidity":93},"wind":{"speed":2.1,"deg":190},"clouds":{"all":100},"rain":{"1h":2.31},"dt":1787322588,"sys":{"sunrise":1787308787,"sunset":1787356779},"timezone":-14400,"id":4459343,"name":"Carrboro","cod":200}"""

-- | Nothing beyond what the schema requires.
documentedMinimum :: String
documentedMinimum = """{"coord":{"lon":-79.0968,"lat":35.9549},"weather":[{"id":800,"main":"Clear","description":"clear sky","icon":"01d"}],"main":{"temp":295.0,"feels_like":295.2,"pressure":1015,"humidity":60},"wind":{"speed":1.5,"deg":10},"clouds":{"all":0},"dt":1787322588,"sys":{"sunrise":1787308787,"sunset":1787356779},"timezone":-14400,"id":4459343,"name":"Carrboro"}"""

-- | Note `cod` is a *string* here, where an observation carries a number.
notFound :: String
notFound = """{"cod":"404","message":"city not found"}"""

unauthorized :: String
unauthorized = """{"cod":401,"message":"Invalid API key. Please see https://openweathermap.org/faq#error401 for more info."}"""

-- | Gateways and proxies return HTML, not JSON. Nothing upstream guarantees a
-- | failing response is even parseable.
gatewayHtml :: String
gatewayHtml = """<html><head><title>502 Bad Gateway</title></head><body><h1>502 Bad Gateway</h1></body></html>"""
