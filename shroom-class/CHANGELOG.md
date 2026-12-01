# Revision history for shroom-class

## 0.1.1.0 -- unreleased

* The bounds admit aeson 2.3, containers 0.8 and time 1.16.
* aeson 2.2.5.1 is the lowest admitted version, since older ones are open to a denial of service
  through JSON numbers with huge negative exponents, [HSEC-2026-0007](https://haskell.github.io/security-advisories/advisory/HSEC-2026-0007.html).

## 0.1.0.0 -- 2026-11-27

* First release. The classes that describe a type to a language model, `Describable` and
  `Surveyable`, and the Template Haskell that derives `Describable` from a type's Haddocks.
