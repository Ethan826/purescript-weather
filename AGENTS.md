# Working in this repository

A PureScript application that reports current conditions for one place, from
two providers: OpenWeather for the forecast, and AviationWeather.gov for
METARs and TAFs.

```
spago build                          # compile
spago test                           # the hermetic suite
spago test --main Test.Contract.Main # the live one — needs the network and a key
spago run                            # the application
```

`spago test` must stay hermetic and must stay at zero warnings. The contract
check is deliberately outside it.

## Dependencies are values, not type classes

**Inject a capability as a record in the environment. Reserve type classes for
abstractions that are general-purpose and lawful.**

A type class buys implicit dispatch and a place to hang laws. If a class has no
laws, you are paying the full price of coherence — one instance per type, chosen
globally, not first-class — to avoid passing an argument. That is a bad trade,
and this codebase has paid it once already and undone it.

So: `Monad`, `Semigroup`, `Newtype` are classes because they have laws you can
reason from. Logging and HTTP are records because they are dependencies.

The shape to follow, taken from [`App.Log`](src/App/Log.purs) and
[`App.Http`](src/App/Http.purs):

```purescript
-- the capability, as a value
newtype HttpClient = HttpClient { get :: String -> Aff Response }

-- the slice of the environment that carries it
type Http r = (http :: HttpClient | r)

-- a function that needs it says so, and says nothing else
getJson :: ∀ r m a. MonadAsk (Record (Http (Logging r))) m => MonadAff m => ...
getJson api codec url = do
  HttpClient client <- asks _.http
  ...
```

Three things follow from this, and each is load-bearing somewhere in the tree:

**Capabilities compose.** [`App.Log.atLeast`](src/App/Log.purs) is a `LogSink ->
LogSink` that filters by level. A retrying or caching HTTP client would be an
`HttpClient -> HttpClient` the same way. You cannot write either against an
instance without a newtype and a fresh set of derives.

**Tests supply a different value, not a different monad.**
[`Test.Stub`](test/Test/Stub.purs) is a whole fake HTTP client with no monad,
no newtype, and no instances — just a record that reads from a `Ref`. It is
what lets [`Test.AviationWeather.Client`](test/Test/AviationWeather/Client.purs)
check that a 204 becomes an empty array and that the API key never reaches the
log, neither of which is reachable from a codec test.

**The signature is the interface.** Ask for the rows you read and no more. A
function constrained on `MonadAsk (Record (Logging r)) m` states that it logs
and says nothing about what else it may touch, and the compiler holds you to
it. [`Test.OpenWeather.Url`](test/Test/OpenWeather/Url.purs) leans on this
directly: its environment is a two-field record with no logger in it, and that
the test typechecks *is* the assertion.

Two forces push the other way, and both are worth naming:

- **Return-position polymorphism.** A record cannot dispatch on a type that
  appears only in the result — `mempty`, `pure`, `bottom`. That genuinely
  requires a class. It is also rare.
- **Constraint sprawl.** `getMetars` carries two constraints today and will
  carry more. If it gets uncomfortable, a class with no methods and a single
  instance implied by its own superclasses bundles them behind one name — a
  constraint synonym standing in for a language feature PureScript lacks, not
  a new abstraction. `App.Log` carried one, `LogM`, and it is gone: it shortened
  six signatures inside the module that declared it, nothing else ever imported
  it, and it read like exactly the effect class this section argues against.
  Reach for the trick when the sprawl is real, not in anticipation of it.

Codecs follow the same rule for the same reason.
[`Data.Codec.Argonaut`](src/AviationWeather/Taf.purs) is value-level where
`FromJSON` is a class, and this codebase needs that: the TAF wire record decodes
`issueTime` with `timestamp` and `validTimeFrom` with `posixSeconds` — two
codecs, one `DateTime`, one record. Under a class you would need a newtype per
encoding.

## Reality beats the specification

[`openapi.yaml`](openapi.yaml) is vendored for reference and is wrong in at
least five places that matter — a misnamed field, a missing enum case, three
"required" fields that arrive null, and a timestamp format that is not the one
sent. Every fixture under `test/Test/AviationWeather` is a real captured
response for that reason.

When the document and the payload disagree, follow the payload and leave a
comment saying the document says otherwise. When something is documented but
unobserved, decide deliberately and say which you did — see the fraction
handling in [`AviationWeather.Conditions`](src/AviationWeather/Conditions.purs),
which parses a form the JSON has never actually sent, and says so.

## Illegal states are unrepresentable, at the boundary

Range checks live in smart constructors whose data constructors are not
exported — `Coordinates`, `BoundingBox`, `IcaoId` — and codecs reuse them
through `CA.prismaticCodec`, so bad data from an API is a decode error rather
than a bad value. `StationQuery` is a sum type because the API requires
identifiers *or* a box, so a request naming neither should not typecheck.

Distinguish units at the type level: `Kelvin`, `Celsius` and `Fahrenheit` are
separate newtypes so a conversion cannot be skipped or applied twice.
Conversions name both ends (`kelvinToFahrenheit`), which leaves the bare names
for the codecs.

## Comments explain why

The tree's comments are uniformly about reasoning, not restatement — why the
status is checked before the codec runs, why the coordinate is logged instead
of the URL, why an identifier that is merely the wrong length has to be
rejected before the request. Match that. A comment that says what the next line
does is noise; one that says what would go wrong otherwise is the point.

## Commits

Conventional commits, and each one must build and pass `spago test` on its own.
A change that renames across modules goes in with the rename, not after it.
