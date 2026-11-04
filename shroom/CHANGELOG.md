# Revision history for shroom

## 0.1.1.0 -- unreleased

* **Breaking: a directly or mutually recursive type with a bare `instance Surveyable X` is rejected
  at compile time, with a message naming the opt-out.** In 0.1.0.0 it hung, before any request was
  sent and on every backend, because the structural default enumerates its properties forever.
  Opt out with `type Property X = Void` or a custom `Property`; `shroom-class`'s changelog has the
  details. Code that is generic over `Structural a` and enumerates it now asks for
  `Finite (Structural a)` in its context. (A recursive schema is in any case rejected by Claude.)
* **Breaking: container fields have their elements' properties, and `Promptable` of `[a]`,
  `NonEmpty a`, `Set a` and `Maybe a` now needs `Surveyable a`** (it was `Describable a`; the
  `Surveyable` instances of the four need it too). A bare prompt of such a container, and a container
  field of a type with the structural default, tells the model the element's properties under a
  label ("Every element: …", "If present: …") and checks them on every element, so a reply that was
  accepted before can get a repair turn. An element type that has only a `Describable` instance
  needs a `Surveyable` one (`type Property X = Void` is enough). A type recursive through a
  container (`data Tree = Node [Tree]`) now hangs before any request is sent, like a directly
  recursive one, and needs the same opt-out. `shroom-class`'s changelog has the details.
* **Behaviour change: a property whose `describeProperties` is `Nothing` is now enforced.** Until
  now the retry loop and `improve` checked a reply against the described properties only, so a
  property without a description was never enforced, whatever its `propertyHolds` said. Every
  property is checked now: a reply that breaks one is retried, its repair message adds a line
  saying that a property without a description was violated (the described ones are worded as
  before), and once the retries are spent the request fails with "Property validation failed",
  and an `improve` reply with a `fine` verdict about such a value is not accepted. So a request
  that succeeded before can now fail. A user who wrote `Nothing` to switch a property off must
  return `True` from `propertyHolds` instead; `Nothing` now only keeps a property out of the
  prompt.
* **New: a call can pass properties of its own.** `promptSingleChecked :: [PropertyCheck a] ->
  Eff es a`, `promptToolsChecked :: [PropertyCheck a] -> [ToolBinding (Eff es)] -> Eff es a` and
  `improveChecked :: [PropertyCheck a] -> a -> Eff es (Maybe a)` in `Control.Monad.Prompt.Effect`
  (which now re-exports `PropertyCheck (..)`) take properties in addition to the type's own.
  The type description stays exactly what a plain call sends, so a backend that caches it is
  unaffected; the model is told the call's properties in one `UserMessage` after the context
  ("For this request, the following properties MUST hold in addition to those in the type
  description:", then one line per described property), sent for that request only and not kept in
  the context. A reply that breaks one is repaired from the same `maxRetries` budget as the type's
  own properties. `promptSingle`, `promptTools` and `improve` are now their `…Checked []` and send
  the same requests as before. The `Checked` variants are single requests like `promptSingle`: a
  type's own `Promptable` strategy does not see the extra properties.
* The bounds admit aeson 2.3, containers 0.8 and time 1.16.
* aeson 2.2.5.1 is the lowest admitted version, since older ones are open to a denial of service
  through JSON numbers with huge negative exponents, [HSEC-2026-0007](https://haskell.github.io/security-advisories/advisory/HSEC-2026-0007.html).

## 0.1.0.0 -- 2026-11-27

* First release. Typed LLM prompting on `effectful`: a program written with `context` and `prompt`
  gets back a typed Haskell value, retried when a reply fails to parse or breaks a property, and
  may offer the model tools its type lists. Released on an unsuspecting world.
