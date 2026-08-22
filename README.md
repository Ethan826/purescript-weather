# purescript-weather

Current conditions for one place, from two providers:

- **OpenWeather** — the forecast, keyed, metric-on-the-wire
- **AviationWeather.gov** — METARs and TAFs, keyless, and considerably stranger

It prints a summary and the raw observation for KRDU:

```
Carrboro: heavy intensity rain, 69.0°F
SPECI KRDU 220004Z 06008KT 1SM TSRA BR SCT015CB BKN033 OVC120 20/19 A3006 RMK AO2 ...
```

The application is small on purpose. It exists to be a place to work on
row-typed environment and error composition against an API that is genuinely
awkward rather than a toy.

## Running it

Copy `.env.example` to `.env` and fill in the one value that is secret:

| Variable | |
|---|---|
| `OPEN_WEATHER_API_KEY` | From <https://openweathermap.org/api>. Free tier is enough. |
| `OPEN_WEATHER_BASE_URL` | `https://api.openweathermap.org/data/2.5/weather` |
| `AVIATION_WEATHER_BASE_URL` | `https://aviationweather.gov/api/data` — no key; the API is open. |
| `LOG_LEVEL` | Optional. `trace`, `debug`, `info` (default), `warn`, `error`. |

Base URLs are configured rather than hardcoded so tests can point at a stub, and
because the AviationWeather OpenAPI document declares no server. Note that
neither base URL may carry a query string of its own.

```sh
spago run          # fetch and print
spago test         # the hermetic suite — no network, no key
npm run bundle     # dist/weather.js, executable, source-mapped
```

`spago test` must stay hermetic and at zero warnings.

## The contract check

There is a second suite that is deliberately **not** part of `spago test`,
because it needs the network, a real key, and request quota:

```sh
spago test --main Test.Contract.Main
```

It fetches live from both providers and fails if either stops returning
something the codecs understand. It is the only thing that would catch a
provider changing their schema — the hermetic tests all run against captured
fixtures, which by construction cannot notice.

## Layout

```
src/App/          environment, logging, HTTP — the parts that are not weather
src/Geo/          coordinates and bounding boxes, range-checked
src/Aviation/     station identifiers and query targets
src/OpenWeather/  the forecast client and its codecs
src/AviationWeather/  METARs and TAFs
src/Weather/      units, and the conversions between them
```

Capabilities — logging, HTTP — are records in the environment rather than type
classes, and functions ask for the rows they read and nothing more:

```purescript
weatherUrl :: forall r m. MonadAsk (OpenWeatherEnv r) m => Coordinates -> m String
```

That signature says this function reads the OpenWeather configuration, does not
log, and cannot make a request. The compiler holds it to all three.
`AGENTS.md` has the reasoning and the rest of the conventions.

## A note on the vendored spec

`openapi.yaml` is AviationWeather.gov's own OpenAPI document, vendored for
reference. It is wrong in at least five places that matter:

- `icgTurb`'s variable is sent as `impactVar`; the document calls it `var`
- cloud cover can be `SKC`, which the enumeration omits
- `base`, `minAlt` and `maxAlt` are documented as required and arrive `null`
- timestamps are ISO 8601, not the `yyyy-mm-dd hh:mm:ss.sssZ` described
- an unknown station is answered with `204 No Content`, not `200 []`

Every fixture under `test/Test/AviationWeather/` is a real captured response for
that reason. When the document and the payload disagree, the payload wins.

There is a sixth divergence worth knowing about, in the other direction: `visib`
is documented as "number or string", and the raw METAR it derives from writes
fractions like `1/4SM` — but the JSON has only ever been observed carrying the
decimal (`0.25`) or the string `"10+"`. The codec reads fractions anyway, and
says so.

## License

None yet.
