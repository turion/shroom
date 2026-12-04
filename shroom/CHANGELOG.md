# Revision history for shroom

## 0.1.1.0 -- 2026-12-04

* The new splices `deriveDescribableWithOptions`, `deriveDescribableExpWithOptions` and
  `deriveJSONAndDescribable` come through `Data.Shroom.Class.TH`, which shroom re-exports.
* The repair message of a broken structural property marks constructor and field names as Haskell
  names, for example `Haskell field lastName: …`. See the changelog of shroom-class for the details.
* The bounds admit aeson 2.3, containers 0.8 and time 1.16.
* aeson 2.2.5.1 is the lowest admitted version, since older ones are open to a denial of service
  through JSON numbers with huge negative exponents, [HSEC-2026-0007](https://haskell.github.io/security-advisories/advisory/HSEC-2026-0007.html).

## 0.1.0.0 -- 2026-11-27

* First release. Typed LLM prompting on `effectful`: a program written with `context` and `prompt`
  gets back a typed Haskell value, retried when a reply fails to parse or breaks a property, and
  may offer the model tools its type lists. Released on an unsuspecting world.
