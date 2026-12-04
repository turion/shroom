# Revision history for shroom-class

## 0.1.1.0 -- unreleased

* `deriveDescribableWithOptions` and `deriveDescribableExpWithOptions` describe a type that is
  encoded with its own aeson `Options` by the keys and tags the model writes, each followed by
  the Haskell name where the two differ. `deriveDescribable` and `deriveDescribableExp` are the
  same at `defaultOptions`.
* The bounds admit aeson 2.3, containers 0.8 and time 1.16.
* aeson 2.2.5.1 is the lowest admitted version, since older ones are open to a denial of service
  through JSON numbers with huge negative exponents, [HSEC-2026-0007](https://haskell.github.io/security-advisories/advisory/HSEC-2026-0007.html).
* `deriveJSONAndDescribable` derives aeson's JSON instances and the description of a type from one
  `Options` value, so that the description and the encoding cannot disagree.
* `describeStructural` marks the constructor and field names in its sentences as Haskell names:
  `Haskell field lastName: …` and `Haskell constructor Letter, Haskell field letterTo: …`
  instead of `Field lastName: …` and `Constructor Letter, field letterTo: …`.

## 0.1.0.0 -- 2026-11-27

* First release. The classes that describe a type to a language model, `Describable` and
  `Surveyable`, and the Template Haskell that derives `Describable` from a type's Haddocks.
