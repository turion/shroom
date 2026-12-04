# shroom 🍄

> *Type-safe AI hallucinations for Haskell.*

LLMs hallucinate.
But with **shroom**, at least your hallucinations will be well-typed and guaranteed to fulfill your specs.
If the model makes something up, it'll be a properly structured something.

## What is it?

**shroom** is a Haskell library for structured, typed LLM prompting.
It allows LLMs to understand the types you have defined in Haskell,
and generate good values for them.

You write a program against `effectful`'s `Prompt` effect using `context` and `prompt`,
pick a backend from `shroom-baikai` — the real Claude API, a model on your
own machine via Ollama, or any other OpenAI- or Anthropic-compatible host —
and get back a typed Haskell value, or a `Text` error explaining what went
wrong.

To create good values, `shroom` automatically uses all information that is visible for humans already,
such as Haddocks, type names, constructor and field names.
You can guide the LLM even further by adding properties in the form of pure Haskell functions,
example values, or additional agent-only documentation.

The LLM may also want to call a tool, for example a web search, to complete an answer.
Tools run in your program, so a tool is like an effect that the model triggers:
Your program decides on the type level which tools it allows, the LLM decides when and how to use them.

```haskell
{-# LANGUAGE DeriveAnyClass, DeriveGeneric, OverloadedStrings, TemplateHaskell, TypeFamilies #-}

import Control.Monad.Prompt                         -- Promptable, and its method `prompt`
import Control.Monad.Prompt.Baikai (claudeBackend)  -- from shroom-baikai
import Control.Monad.Prompt.Effect (context, defaultPromptConfig, runPromptResultEff)
import Data.Shroom.Class.TH (deriveDescribable)
import Data.Aeson (FromJSON, ToJSON)
import Data.OpenApi (ToSchema)
import Data.Shroom.Class (Surveyable (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Universe.Class (Finite, Universe)
import GHC.Generics (Generic)
import System.Environment (getEnv)

-- | A user with a name and an email address.
data User = User { userName :: Text, userEmail :: Text }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

$(deriveDescribable ''User)

data UserProperty = UserEmailHasAtSign
  deriving (Bounded, Enum, Universe, Finite, Eq, Ord, Show)

instance Surveyable User where
  type Property User = UserProperty
  describeProperties _ UserEmailHasAtSign = Just "The email address must contain an '@' character."
  propertyHolds user UserEmailHasAtSign = T.elem '@' (userEmail user)

instance Promptable User

main :: IO ()
main = do
  apiKey <- T.pack <$> getEnv "ANTHROPIC_API_KEY"
  backend <- claudeBackend apiKey
  result <- runPromptResultEff backend defaultPromptConfig $ do
    context "Give me a user starting with A"
    prompt @User
  print result -- Might print Right (User { userName = "Alice", userEmail = "alice@example.org" }) or something else entirely
```
The model hallucinates something. `shroom` ensures it's a type-checking `User`.

## Quickstart

`shroom` itself carries no LLM client — build a `Backend` with one of
`shroom-baikai`'s four constructors (`Control.Monad.Prompt.Baikai`) and hand
it to `runPromptResultEff`:

```haskell
-- The real Claude API:
backend <- claudeBackend apiKey

-- A model on your own machine, through Ollama's OpenAI-compatible endpoint:
backend <- localOllamaBackend "qwen3:8b"

-- Any other OpenAI-compatible host (a hosted one, or a self-hosted vLLM / llama.cpp server):
backend <- openAICompatBackend "https://my-host.example" "my-model" (Just "my-api-key")

-- Any other Anthropic-compatible host:
backend <- anthropicCompatBackend "https://my-anthropic-proxy.example" "my-model" "my-api-key"
```

`openAICompatBackend`'s key is `Maybe Text`: pass `Nothing` for a host that
checks no credential at all (a bare local Ollama or llama.cpp server).
`anthropicCompatBackend`'s key is a plain `Text` — every Anthropic-compatible
host, hosted or local, wants something in that slot.

For the local case: install and start [Ollama](https://ollama.com), then run
`ollama pull qwen3:8b` before the first call — `qwen3:8b` is small enough for
a laptop and strong enough at structured output and tool calls to be worth
recommending. Running the server declaratively on NixOS instead? This
flake's `nixosModules.ollama-shroom` pulls a model on activation and can
keep it resident between runs — but its own default is sized for a small CI
server, not a laptop, so set `services.ollama.shroom.model = "qwen3:8b";` to
match the recommendation above.

Want a different Claude model than `claudeBackend`'s default? Point
`anthropicCompatBackend` at the real API instead of a proxy —
`anthropicCompatBackend "https://api.anthropic.com" "claude-sonnet-5" apiKey`
talks to the same official endpoint with a model id of your choice.

No key, no network, at all? `Control.Monad.Prompt.FileMock`'s
`fileMockBackend` reads canned JSON responses from files on disk and prints
the exact prompt text it would have sent — the way to see what shroom
actually generates without calling anything.

Writing your own adapter instead of using `shroom-baikai` at all?
`Control.Monad.Prompt.Backend`'s module Haddock explains the single-function
`Backend` interface to satisfy — reach for it if `shroom-baikai`'s own
dependency on the `baikai` family ever becomes a problem.

## The typeclass hierarchy

shroom uses three typeclasses that form a hierarchy:

```
Describable          — describeType: one sentence (auto-derived from Haddock)
    └── Surveyable   — Property, propertyHolds, describeProperties, examples (`Property` has no default)
            └── Promptable (+ ToSchema, FromJSON)  — prompt: the program that requests a value
```

- **`Describable`** — attach a one-sentence description to a type.
  Use `$(deriveDescribable ''MyType)` from `Data.Shroom.Class.TH` to derive
  `describeType` automatically from your Haddock comment. The prompt text then also carries the
  docs of **every type `MyType` refers to**, once each (a type's constructors and fields, record
  or positional, are documented too). So **every field type needs a `Describable` instance**, from
  an earlier splice or the same one (a missing one is a compile error), and **a parameterised
  type derives** (`data Choice a = …` gets `Describable a => Describable (Choice a)`). The
  migration steps are in [`shroom-class/CHANGELOG.md`](shroom-class/CHANGELOG.md).  Check what a
  type sends with `T.putStrLn (description (Proxy @MyType))` in `cabal repl`.

- **`Surveyable`** — properties and examples of a type. Every instance states its `Property`;
  there is no default, and an instance without `type Property` does not compile. Write
  `type Property MyType = Structural MyType` to describe and check the properties of `MyType`'s
  fields (`MyType` derives the `generics-sop` classes `SOP.Generic` and `SOP.HasDatatypeInfo`), or
  `type Property MyType = Void` for no properties; both need no methods. The rest of the instance:
  - `Property` — an enumeration of properties: `Void`, `Structural a`, or a type of your own.
    The `Surveyable` Haddock lists the common choices with their caveats and quotes the errors a
    missing `type Property` gives
  - `propertyHolds` / `describeProperties` — properties to validate after parsing; a custom
    `Property` must define **both**. It replaces the fields' properties, unless you combine them as
    `Either MyProperty (Structural MyType)`, see `Data.Shroom.Class`
  - `examples` — sample values to include in the prompt

  A type's properties are fixed by its instance. A single call can add properties of its own, see
  [Properties passed at the call](#properties-passed-at-the-call).

- **`Promptable`** — a single method,
  `prompt :: (Prompt :> es, State [ContextItem] :> es) => Eff es a`,
  the `effectful` program that requests a value of the type from the LLM.
  The default is `Control.Monad.Prompt.Effect.promptSingle`, a single request: it sends
  `RequestPrompt`, which renders the prompt from the type's description, properties and examples,
  annotated with JSON field types, and never consults the type's `Promptable` instance.
  `instance Promptable MyType` with no body is the normal case; override `prompt` to add
  type-specific context, fallback logic, or any other custom program. Such a strategy never sees the
  properties a call passes (`promptSingleChecked` and friends, see
  [Properties passed at the call](#properties-passed-at-the-call)); that section also shows how to
  enforce them on a type with its own strategy.

## Prompting a type part by part

`instance Promptable MyType` asks for the whole value in one request. For a record or sum whose
parts must cohere, derive the instance via `Generically` instead:

```haskell
deriving via Generically Musician instance Promptable Musician
```

`prompt` then builds a `Musician` field by field (for a sum, it first asks which constructor),
each field through its own type's `Promptable`, and finishes with an `improve` pass. It needs
`SOP.Generic` and `SOP.HasDatatypeInfo` for the type (and `generics-sop` in your `build-depends`),
and takes effect only through the class method `Promptable.prompt`, not
`Control.Monad.Prompt.Effect.promptSingle`. Derive the leaves with single requests and `Generically`
only the composites. The module Haddock of `Control.Monad.Prompt.Promptable` is the guide: what each
call does, what it costs, how containers and recursive types behave.

## Prompt chaining

`Eff` is a monad, so you can chain multiple prompts together. Each call to
`prompt` is a separate LLM request, but they share the same
accumulated context. The examples in this and the next two sections are statements for
`main`'s do-block, with `backend` as above and `Score`, `Talk` and the like derived the way
`User` is (the Parallel section's are `Eff` statements, so they sit inside a
`runPromptResultEff … $ do` block there); they need these imports besides the ones of the first
example:

```haskell
import Control.Monad.Prompt.Effect (orElse, promptPar, promptsParallel, withContext)
```

Chaining:

```haskell
result <- runPromptResultEff backend defaultPromptConfig $ do
  context "The user Alice is an expert programmer:"
  user  <- prompt @User                                         -- first LLM call
  score <- withContext "Rate this user's awesomeness." (prompt @Score)   -- second LLM call, still sees "The user Alice is an expert programmer:"
  pure (user, score)
```

## Parallel prompts

Parallelism is explicit, never hidden inside an operator. Plain `<*>` runs
sequentially, the same as any other `Applicative` — reach for `promptPar` or
`promptsParallel` to actually run independent prompts concurrently, via
`effectful`'s `Concurrent` effect:

```haskell
result <- runPromptResultEff backend defaultPromptConfig $ do
  -- Two independent prompts, run concurrently:
  (user, score) <- promptPar (prompt @User) (prompt @Score)

  -- A list of independent prompts, all in parallel:
  talks <- promptsParallel [ withContext ("Speaker: " <> speakerName spk) (prompt @Talk) | spk <- speakers ]
  pure (user, score, talks)
```

Context added *inside* a parallel branch is local to that branch — it does not
leak to sibling branches or to subsequent steps in the chain.

## Context model

- `context "..."` adds text to the *global* conversation context, visible to
  all subsequent prompts in the chain.
- `withContext "..." (prompt @T)` sends a *prompt-local* extra message alongside one
  specific request — it doesn't accumulate into the global context. (`promptSingleWith @T "..."`
  is the same for the single request that skips `T`'s `Promptable` strategy.)
- For fine-grained control, `addContextItem` and `withContextItem` accept
  `ContextItem` values (`SystemMessage`, `UserMessage`, or `AssistantMessage`)
  directly, letting you build structured multi-turn conversation history.

## Properties passed at the call

A type's own properties are fixed by its `Surveyable` instance. Sometimes only the call knows a
property: which values a field may take depends on what the program was given. A `PropertyCheck a`
is one such property as a value, the text the model is told (`description :: Maybe Text`) and the
check (`holds :: a -> Bool`). A call passes a list of them with `promptSingleChecked ps`,
`promptToolsChecked ps tools` or `improveChecked ps x` from `Control.Monad.Prompt.Effect`, which
re-exports `PropertyCheck (..)`; `promptSingle`, `promptTools` and `improve` are these with `[]`.
A reply that breaks one is repaired and retried, within the same `maxRetries` budget as for the
type's own properties. (`promptToolsChecked` checks the final reply only; tool arguments are not
validated against the properties.)

An example in the shape of a real call: a record with a `kehrbezirk` field, which must be one of
the Kennungen the program was given.

```haskell
data Besuch = Besuch { kehrbezirk :: Text, bemerkung :: Text }  -- derived like `User` above

nurDieseKennungen :: [Text] -> PropertyCheck Besuch
nurDieseKennungen kennungen =
  PropertyCheck
    { description = Just ("kehrbezirk must be one of: " <> T.intercalate ", " kennungen)
    , holds = \b -> kehrbezirk b `elem` kennungen
    }

-- … in the Eff program, with `kennungen :: [Text]` in scope:
besuch <- promptSingleChecked @Besuch [nurDieseKennungen kennungen]
```

Record syntax needs `GHC2024` or `DisambiguateRecordFields` in the building module whenever
`description` the function of `Data.Shroom.Class` is also in scope; without one it is an
"Ambiguous occurrence", as in a package built with `Haskell2010` or `GHC2021`. There, build it
positionally instead, the same value:

```haskell
PropertyCheck (Just ("kehrbezirk must be one of: " <> T.intercalate ", " kennungen))
              (\b -> kehrbezirk b `elem` kennungen)
```

Reading a field of a `PropertyCheck`, as `c.holds`, needs `OverloadedRecordDot`; the guarded form
below uses it.

What the model is told. The type description keeps only the type's own properties, so it is the
same text from call to call, and a backend that caches the prompt prefix stays valid. The call's
properties go in a message of their own, sent after the context for that request only (a
`withContext` message comes before it, and for `improveChecked` it follows the question), headed
"For this request, the following properties MUST hold in addition to those in the type
description:" with one `- <description>` line each. That message is not kept: the context left
behind is the one before the request plus the reply. A property without a description
(`description = Nothing`) is left out of the message, but still enforced. When it fails, the model
is told in the repair message, as one line among the violated properties:
`- A property without a description was violated.`, and the same line is in the final error
(`Property validation failed:`) once the retries are spent.

**With a type's own strategy.** For a type with the default strategy, `promptSingleChecked ps` is
`prompt` plus the properties, in the same request. For one with its own strategy (a
`deriving via Generically`, a hand-written `prompt`) it is not: `promptSingleChecked` is a single request, so
the strategy never sees the call's properties. A wrapper generic over `Promptable a` must therefore
not switch from `prompt` to `promptSingleChecked`: for every type with its own strategy that
silently skips the strategy. The way round is the guarded form: run the strategy, and ask
`improveChecked` only if the value it produced breaks a call-site property:

```haskell
-- needs OverloadedRecordDot, for `c.holds`
x <- prompt @T
if all (\c -> c.holds x) ps
  then pure x
  else fromMaybe x <$> improveChecked ps x   -- fromMaybe from Data.Maybe
```

Without the extension, match `PropertyCheck` positionally instead; the same test, and it needs no
extension (as when building the value positionally above):

```haskell
if all (\(PropertyCheck _ ok) -> ok x) ps
```

It costs one `improve` turn (plus its repairs, if the reply breaks a property) only when the
strategy's value breaks a call-site property. In that branch `x` breaks a property, so
`improveChecked` answers `Nothing` ("`x` is good as it is") only when `x` satisfies every property,
which it does not here: in practice it returns `Just` a value that satisfies them all, and
`fromMaybe x` just unwraps it totally. If the replies keep breaking a property past `maxRetries`,
the call fails with the `Property validation failed:` error.

## Falling back with `orElse`

`Eff` has no `Alternative` instance, so shroom doesn't claim one — there is no
`<|>`. Use `orElse` to try one program and fall back to another if it fails;
it restores context to how it stood before the failing attempt, so nothing
the failing branch added leaks to the fallback or to subsequent steps:

```haskell
result <- runPromptResultEff backend defaultPromptConfig $
  prompt @RichUser `orElse` fmap toRichUser (prompt @SimpleUser)
```

## Prior art & inspiration

shroom was directly inspired by Gabriella Gonzalez's blog post
[*Prompt chaining reimagined with type inference*](https://haskellforall.com/2025/05/prompt-chaining-reimagined-with-type_2)
(Haskell for All, 2025).

### Grace

The post introduces **Grace**, a research DSL for prompt engineering built around
*bidirectional type inference*: rather than manually declaring JSON schemas, Grace
infers them from how outputs are used downstream in the program. For example:

```grace
numbers.x + numbers.y : Integer
```

The compiler sees the field accesses and arithmetic, and automatically generates the
JSON schema `{ x: Integer, y: Integer }` to send to the model — no schema
declaration needed. Field names can embed human-readable descriptions
(`"The character's personal arc": Text`), sum types model tool selection, and
`import prompt` lets a model generate Grace expressions (recursive prompt chains).

Grace is a proof-of-concept research prototype. It lives on
the [`gabriella/llm`](https://github.com/Gabriella439/grace) branch of the Grace
repository.

### How shroom relates to Grace

shroom takes the same core idea — typed, structured, multi-step LLM prompting in
Haskell — but as a **library** embedded in ordinary Haskell rather than a new DSL.
The tradeoff:

| | Grace | shroom |
|---|---|---|
| Schema source | Inferred from usage | Explicit `ToSchema` instance |
| Sum-type routing | ✓ (inferred) | ✓ (`prompt @SumType`, then `case`) |
| Property validation + retry | — | ✓ (`Surveyable` / `propertyHolds`) |
| Parallel prompts | — | ✓ (`promptPar`, `promptsParallel`) |
| Multiple LLM backends | — | ✓ (`shroom-baikai`: Claude, any OpenAI-/Anthropic-compatible host — including local Ollama) |
| Code generation | ✓ | — |
| Haddock → prompt description | — | ✓ (TH splice, field docs auto-annotated) |
| Production-ready | proof-of-concept | closer |
| Embedding | own DSL | full Haskell |
| `FromJSON` / schema must agree | n/a | ✓ (not enforced automatically — must be consistent) |

The main thing shroom does *not* have from Grace is automatic schema inference —
you write `ToSchema` and `Describable`/`Surveyable` instances yourself (or derive them). In
exchange you get property validation, automatic retry with feedback, and backends
that actually work today.

### Where shroom sits now

shroom was last touched in mid-2026, and the Haskell LLM-library field moved underneath it in the
meantime. The two projects an earlier version of this README benchmarked against —
[**intelli-monad**](https://hackage.haskell.org/package/intelli-monad) and
[**louter**](https://hackage.haskell.org/package/louter) — have both been dormant since
2026-05-05. What actually occupies this space now is **`baikai` + `shikumi`** (Nadeem Bitar, 18
Hackage packages since May 2026) and a ground-up-rewritten **`langchain-hs`** 0.0.5.0.

Racing either on their own ground is a race shroom loses: streaming, compaction, multimodal
input, routing, budget control, evaluation and MCP are already theirs, with more hands on them
than this project has. So shroom stopped trying to be a competing framework and became the layer
underneath one: `shroom` turns a documented Haskell type into what an LLM needs — prompt text, a
JSON schema, properties to validate against, and the correction message when they're violated —
and depends on no LLM client of its own; `shroom-baikai` supplies the transport, built on the same
`baikai` family shikumi itself sits on.

What shroom has that neither of them do is the Haddock-to-prompt TH splice: `deriveDescribable`
extracts a type's documentation, its constructors' and fields' docs (record and positional), and the docs
of every type it refers to, at compile time, so the documentation
*is* the prompt engineering and the two cannot drift. shikumi's `Signature` instructions and
`FieldMeta` descriptions are hand-written `Text`; so are langchain-hs's. That makes both
potential **consumers** of shroom's pure half (`Data.Shroom.*`, the part of the library that
depends on neither `effectful` nor a transport) rather than only rivals — a planned
`shroom-shikumi` package feeds shikumi's own instruction and validation machinery from the same
types shroom already describes, instead of shikumi's callers writing that prose twice.

| | shikumi | langchain-hs | shroom |
|---|---|---|---|
| Field/tool descriptions | hand-written `Text` (`FieldMeta`) | hand-written `Text` | derived from Haddock (`deriveDescribable`) |
| Providers | via the `baikai` family | Gemini, Ollama, OpenAI (no Claude) | via `shroom-baikai`: Claude, any OpenAI-/Anthropic-compatible host |
| Streaming, compaction, multimodal, routing, budgets, evaluation, MCP | ✓ (its ground) | partial | not attempted — see above |
| Property validation + retry | — | — | ✓ (`Surveyable` / `propertyHolds`, auto re-prompt) |
| A program's tool surface is in its type | — | — | ✓ (`Tool t :> es`; a program cannot call a tool it wasn't given) |

**Schema / `FromJSON` consistency.** None of the three enforce automatically that the schema sent
to the LLM and the type used to parse its response agree on the wire format — the schema instructs
the LLM what to produce, and the codec deserialises what it produces. A custom `FromJSON` that
expects a different encoding than the schema describes will silently fail to parse. (A planned feature, listed in [TODO.md](TODO.md), is one definition yielding both, which would close this gap for shroom itself.)

### Prompt chaining best practices

shroom follows [Anthropic's prompt chaining recommendations](https://platform.claude.com/docs/en/docs/build-with-claude/prompt-engineering/chain-prompts):

- **One prompt, one type** — each `prompt @T` call targets a single type.
- **Explicit context passing** — `context` for global state, `withContext` for local.
- **Validation checkpoints** — `propertyHolds` validates each response before
  the chain continues.
- **Self-correction** — on failure the model is re-prompted with the invalid response
  and a description of the violated properties.
- **Typed handoffs** — every step in the chain produces a well-typed Haskell value.

**Branching and routing** are fully supported: `prompt @SumType` returns a typed
Haskell sum type; use ordinary `case` to take different paths through the chain.

See [TODO.md](TODO.md) for planned features.

## Installation

The source holds three packages:

- **`shroom-class`** — describes types: `Describable`, `Surveyable` and `deriveDescribable`
  (`Data.Shroom.Class`, `Data.Shroom.Class.TH`). It has no program layer and no LLM client.
- **`shroom`** — prompts: `Promptable`, the `Prompt` effect and the rest of the program layer. It
  depends on `shroom-class` and re-exports both of its modules, so a package that depends on
  `shroom` needs no new import and no new `build-depends` entry.
- **`shroom-baikai`** — the adapters that reach a provider. `shroom` alone can describe a type and
  build a prompt, but reaches no provider at all without one.

To prompt, add both of the last two to your `cabal` file:

```
build-depends: shroom, shroom-baikai
```

### A package that only describes its types

A package that only describes its types — for example one that is also built for a frontend —
depends on no shroom package other than `shroom-class`, and so not on `shroom`:

```
build-depends: shroom-class, aeson, openapi3, generics-sop
ghc-options: -haddock
```

Next to the types it holds the `Describable` and `Surveyable` instances
(`$(deriveDescribable ''T)`; `-haddock` is needed because `deriveDescribable` reads the type's and
its fields' Haddock comments) **and** the `ToJSON`, `FromJSON` and `ToSchema` instances that
`Promptable` needs. Those instances come from `aeson` and `openapi3`, so both are listed above.
`openapi3` costs nothing extra, since it is already in `shroom-class`'s dependency closure, but it
still has to be listed: cabal hides a package that is only a transitive dependency.

Every field type of a derived type needs a `Describable` instance too, from an earlier or the same
splice; see the migration note in [`shroom-class/CHANGELOG.md`](shroom-class/CHANGELOG.md).

`type Property T = Structural T` in `T`'s `Surveyable` instance surveys the fields of `T`: their
properties become properties of `T`. That needs the two `generics-sop` classes next to the others,
which is why `generics-sop` is listed above (again, cabal hides it otherwise):

```haskell
import Generics.SOP qualified as SOP

data T = T { ... }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, SOP.Generic, SOP.HasDatatypeInfo)
```

A type that wants no properties says `type Property T = Void` in its `Surveyable` instance
instead, and needs neither `generics-sop` class. There is no default: an instance that states
no `type Property` does not compile.

A type that declares a `Property` for `Surveyable` also needs a `Universe` and a `Finite` instance
for it (`Finite` declares that its properties end), which makes `universe-base` a further
`build-depends` entry, and then has to write both `propertyHolds` and `describeProperties`. Then
only the one-line `instance Promptable T` has to live where `shroom` is a dependency, typically the
package that runs the prompts.

### Building from source

None of these is on Hackage yet (a release is planned, see [TODO.md](TODO.md)). For now, point your `cabal.project`
at the source, which holds them as sibling directories:

```
packages:
  path/to/shroom
  path/to/shroom-baikai
  path/to/shroom-class
```

A `cabal.project` that lists `shroom`'s packages by path, or a `source-repository-package` with
`subdir:`, must list `shroom-class` too.

## Disclaimer

No mushrooms were harmed in the making of this library. Any resemblance to
actual hallucinogens, purely coincidental. Side effects may include
well-typed outputs, reduced prompt engineering anxiety, and an inexplicable
fondness for operational monads.
