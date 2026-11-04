# Revision history for shroom-class

## 0.1.1.0 -- unreleased

* **Breaking: a directly or mutually recursive type with a bare `instance Surveyable X` is
  rejected at compile time, with a message naming the opt-out.** With the structural default,
  `universe @(Structural X)` would never end for a type with a field of its own type, also under a
  container (`data Expr = Lit Int | Neg Expr`, `data Tree = Node [Tree]`), or that reaches itself
  through another type's bare instance, or through a polymorphic type instantiated at the recursive
  one (`data Grouping = Grouping (NonEmpty (Branch Cond Grouping))`). `description` and shroom's
  retry loop would then run forever, in `shroom` before any request is sent and on every backend,
  which is what such an instance did in 0.1.0.0. Now the `Universe` and `Finite` instances of
  `Structural X` carry a check, `NoStructuralLoop X`, that walks the field types' structural
  properties and fails with a `TypeError` when it meets a type again on its way down, so the bare
  instance itself does not compile; the error names the type and says to give it
  `type Property X = Void`, which drops the properties of its other fields too, or a `Property` that
  does not contain `Structural X`. Two fields of one structural type are no recursion, and a
  polymorphic bare instance such as `instance (Surveyable a) => Surveyable (Pair a)` is accepted, its
  check being made where `a` is instantiated. Code that is generic over `Structural a` and
  enumerates it now asks for `Finite (Structural a)` (or `NoStructuralLoop a`) in its context. The
  test suite checks the rejection by compiling the fixtures in `test/fixtures` with
  `ghc -fno-code`.
* **Breaking: a `Property` type must be `Finite`, not only `Universe`.** `Surveyable`'s superclass
  is now `Finite (Property a)` (from `Data.Universe.Class`, `universe-base`) instead of `Universe
  (Property a)`, and `typeProperties` enumerates with `universeF`. Migrate each property type by
  adding `Finite` to its deriving clause beside `Universe` (`deriving (Bounded, Enum, Universe,
  Finite, Eq, Ord, Show)`, or `deriving anyclass (Universe, Finite)`); `Finite` needs no method, as
  `cardinality` has a default. `Void` and `Either` already have one, and `Structural` gets one
  beside its `Universe`. Why: a `Finite` instance is a declaration that the universe eventually
  ends, which is what shroom assumes when it tells and checks every property; a type recursive
  through a container whose properties never end is the case this is meant to make visible. One
  visible change: universe-base's `Finite (Either a b)` lists every `Left` before every `Right`,
  where `universe` interleaves them, so for the documented `Either XProperty (Structural X)`
  property type a type's own properties now come before those of its fields (for
  `ConferenceSchedule`, its "Every slot" line moves from second to last), in the prompt and in the
  order of repair. Every other order is unchanged.
* **Breaking: `examples` returns a list, `examples :: Proxy a -> [a]` (it was `Set a`).** Migrate
  each definition by dropping the `Set`: `S.fromList xs` becomes `xs` and `S.singleton x` becomes
  `[x]`. The examples are now shown in the order given, neither sorted nor deduplicated (a `Set`
  sorted them by `Ord`; keep that order to leave the rendered prompt as it was), and they need no
  `Ord`. Why: a `Set` is nominal in its element and cannot be coerced, so a newtype's `Surveyable`
  instance could not be derived by `deriving via`; a list can.
* **Breaking: container fields have their elements' properties, and the container instances need
  `Surveyable a`.** The `Surveyable` instances of `[a]`, `NonEmpty a`, `Set a` and `Maybe a` now have
  `Property (f a) = Property a`: each property of the element is told to the model under a label
  ("Every element: …", for `Maybe` "If present: …") and checked on every element, vacuously for
  `Nothing` and an empty container. So under a bare instance (the structural default), a
  `[Speaker]` or `Maybe Name` field now contributes its element's properties to the type's
  `description` and checks, as `Field speakers: Every element: …`. **A reply that was accepted
  before can now fail a property of an element and get a repair turn.** The instances' context is
  now `Surveyable a` instead of `Describable a`, so an element type that has only a `Describable`
  instance (the field of a type with a bare `Surveyable` instance, or a bare `[Foo]`) needs a
  `Surveyable` instance as well (`type Property Foo = Void` is enough). One definition, the newtype
  `Every label f a` over any `Foldable` `f` (with `everyHolds` and `describeEvery`), backs the four
  by `deriving via`, and a container of your own gets its element's properties with one line,
  `deriving via (Every "Every entry" Roster a) instance (Surveyable a) => Surveyable (Roster a)`
  (needs `DerivingVia` and `UndecidableInstances`, as the associated `Property` is a type family
  application). Nothing needs lifting by
  hand any more: a hand-written lift of such a field combined with `Structural X` would tell and
  check each element property twice. **A type recursive through a container** (`data Tree = Node
  [Tree]`) is rejected with a bare instance, like a directly recursive one, and needs the same opt-out
  (`type Property X = Void` or a custom `Property`). To keep the type's other properties, name the
  properties of its non-recursive fields and check the recursive field with `everyHolds`; the
  `Surveyable` Haddock shows it for `data Section = Section {heading :: Title, subsections ::
  [Section]}`. Part of <https://github.com/turion/shroom/issues/18>.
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
  one entry per element of `universeF @(Property a)` with `describeProperties`'s description and the
  check `propertyHolds`, and `propertyLines :: [PropertyCheck a] -> [Text]`, the `"- <description>"`
  lines of a list of properties, leaving out an undescribed one. `description` draws its property
  section from `propertyLines typeProperties`; its output is unchanged.
* The bounds admit aeson 2.3, containers 0.8 and time 1.16.
* aeson 2.2.5.1 is the lowest admitted version, since older ones are open to a denial of service
  through JSON numbers with huge negative exponents, [HSEC-2026-0007](https://haskell.github.io/security-advisories/advisory/HSEC-2026-0007.html).

## 0.1.0.0 -- 2026-11-27

* First release. The classes that describe a type to a language model, `Describable` and
  `Surveyable`, and the Template Haskell that derives `Describable` from a type's Haddocks.
