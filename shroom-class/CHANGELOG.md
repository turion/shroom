# Revision history for shroom-class

## 0.1.1.0 -- unreleased

* **`Data.Shroom.Class` is split into a module per class; it still exports everything.** The new
  `Data.Shroom.Class.Describable` holds the class `Describable`, its helpers (`Described`, `reach`,
  `reachableTypes`) and every `Describable` instance; `Data.Shroom.Class.Surveyable` holds the class
  `Surveyable`, `typeProperties`, every `Surveyable` instance, `everyHolds` and `describeEvery`,
  `Structural` and its machinery, `PropertyDefault`, and `description`. `Data.Shroom.Class`
  defines nothing and re-exports these two modules and `Data.Shroom.Class.PropertyCheck`, so
  every name it exported before is still exported from it and no import has to change. Nothing
  behaves differently. One visible difference: the name in the compile error for a custom
  `Property` that leaves out a method is now `Data.Shroom.Class.Surveyable.$dm…`.
* **New: a property as a value, `PropertyCheck a`, in the new module `Data.Shroom.Class.PropertyCheck`
  (re-exported by `Data.Shroom.Class`).** `PropertyCheck {description :: Maybe Text, holds :: a ->
  Bool}` is one property: what the model is told (`Nothing`: left out of the prompt's property list)
  and the check. The module has `NoFieldSelectors`, so the field `description` does not clash with
  the `description` function; read a field with `OverloadedRecordDot` (`c.description`, `c.holds`).
  Record construction next to the `description` function needs `GHC2024` or
  `DisambiguateRecordFields`; under `Haskell2010` or `GHC2021` build it positionally,
  `PropertyCheck (Just "…") check`. Also new: `typeProperties :: Surveyable a => [PropertyCheck a]`,
  one entry per element of `universe @(Property a)` with `describeProperties`'s description and the
  check `propertyHolds`, and `propertyLines :: [PropertyCheck a] -> [Text]`, the `"- <description>"`
  lines of a list of properties, leaving out an undescribed one. `description` draws its property
  section from `propertyLines typeProperties`; its output is unchanged.
* The bounds admit aeson 2.3, containers 0.8 and time 1.16.
* aeson 2.2.5.1 is the lowest admitted version, since older ones are open to a denial of service
  through JSON numbers with huge negative exponents, [HSEC-2026-0007](https://haskell.github.io/security-advisories/advisory/HSEC-2026-0007.html).

## 0.1.0.0 -- 2026-11-27

* First release. The classes that describe a type to a language model, `Describable` and
  `Surveyable`, and the Template Haskell that derives `Describable` from a type's Haddocks.
