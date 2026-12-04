{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Data.Shroom.Class.Describable
Description : The class that gives a type the description the model is told.

The class 'Describable', with which a type tells the model what it means, and
the helpers for listing the types it refers to. The instances for the base
types, the containers and t'Generically' live here with the class, so that none
of them is an orphan.

"Data.Shroom.Class" re-exports everything here.
-}
module Data.Shroom.Class.Describable (
  -- * Describable

  -- ** The class
  Describable (..),

  -- ** Referenced types
  Described (..),
  reach,
  reachableTypes,
) where

-- base
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Proxy (Proxy (..))
import Data.Typeable (TypeRep, Typeable, typeRep)
import GHC.Generics (Generically (..))
import Numeric.Natural (Natural)

-- containers
import Data.Set (Set)
import Data.Set qualified as S

-- text
import Data.Text (Text)

-- aeson
import Data.Aeson (ToJSON)

-- time
import Data.Time (Day, UTCTime)

{- | A class for giving a type a one-sentence description, so that the model
knows what the type means.

Use @$(deriveDescribable ''MyType)@ from "Data.Shroom.Class.TH" to derive
this from the Haddock comments on the type declaration.

'Typeable' is a superclass so that 'Data.Shroom.Class.Surveyable.description' can tell types apart when it
lists each reachable type once.

== The descriptions that reach the model

'Data.Shroom.Class.Surveyable.description' sends the requested type's own 'describeType', and then, in a
section of their own, the 'describeType' of every type it can reach through
'referencedTypes', each once. 'Data.Shroom.Class.TH.deriveDescribable' writes
'referencedTypes' for you. __A hand-written instance that does not write it contributes no reachable types:__
the types it refers to are not described to the model.
-}
class (ToJSON a, Typeable a) => Describable a where
  {- | A one- or two-sentence description of what the type represents,
    and what the constructors and fields mean.
  -}
  describeType :: Proxy a -> Text

  {- | The types whose descriptions the model also needs in order to produce
    an @a@: typically the types of its fields. 'Data.Shroom.Class.Surveyable.description' follows these
    transitively and lists each type once, so an entry may refer back to the
    type itself or to another entry without harm.

    Build an entry for a field type @t@ with @'reach' \@t@, which takes the
    container and base types out and passes their elements through. Defaults
    to the empty list.
  -}
  referencedTypes :: Proxy a -> [Described]
  referencedTypes _ = []

  {- | Whether the type gets a section of its own in the list of reachable
    types. Defaults to 'True'.
  -}
  hasOwnSection :: Proxy a -> Bool
  hasOwnSection _ = True

  {- | The identity of the type that 'Data.Shroom.Class.Surveyable.description' reports on, by which
    'reachableTypes' keeps that type out of its own list of reachable types.
    Defaults to the type's own t'Data.Typeable.TypeRep'. A transparent newtype wrapper (@t'Generically' X@)
    forwards to the wrapped type's, because 'Data.Shroom.Class.Surveyable.description' runs at
    the wrapper while the types that refer back to @X@ name @X@ itself.

    == Writing a transparent newtype wrapper

    A transparent newtype wrapper @W a@ stands for @a@ without being a type of its own to
    the model. Its 'Describable' instance must forward 'describeType', and the
    three methods beyond it:

    * 'referencedTypes' forwards to @a@'s (@referencedTypes _ = referencedTypes (Proxy \@a)@),
      not @'reach' \@a@, which would list @a@ under itself;
    * 'hasOwnSection' is 'False', so the wrapper gets no section;
    * 'describedIdentity' forwards to @a@'s. Forget this one and 'reachableTypes'
      lists the requested type under itself.

    @t'Generically' a@ is such a wrapper, and its instances are a model for one of your own.
  -}
  describedIdentity :: Proxy a -> TypeRep
  describedIdentity = typeRep

{- | A type of which only the 'Describable' instance is known, to put types of
different kinds into one list. Used by 'referencedTypes'.
-}
data Described
  = -- | Packs the type behind the t'Proxy', together with its 'Describable' instance.
    forall t. (Describable t) => Described (Proxy t)

{- | The entries a field of type @t@ contributes to 'referencedTypes': @t@ itself
if it has a section of its own ('hasOwnSection'), otherwise whatever @t@ itself
references. So a field of type @[Speaker]@ or @Maybe Speaker@ contributes
@Speaker@, and a field of type @t'Text'@ contributes nothing:

@
referencedTypes _ = reach \@Person <> reach \@[Address] <> reach \@Text
@
-}
reach :: forall t. (Describable t) => [Described]
reach
  | hasOwnSection (Proxy @t) = [Described (Proxy @t)]
  | otherwise = referencedTypes (Proxy @t)

-- | Every type reachable from @a@ through 'referencedTypes' that has a section, see 'Data.Shroom.Class.Surveyable.description'.
reachableTypes :: forall a. (Describable a) => Proxy a -> [Described]
reachableTypes p = go (S.singleton (describedIdentity p)) (referencedTypes p)
  where
    -- Breadth first: the whole frontier is emitted before anything it references.
    go _ [] = []
    go seen frontier =
      let (seen', visited) = foldl' visit (seen, []) frontier
          visited' = reverse visited
       in filter hasSection visited' <> go seen' (concatMap children visited')
    visit (seen, acc) d@(Described q)
      | typeRep q `S.member` seen = (seen, acc)
      | otherwise = (S.insert (typeRep q) seen, d : acc)
    hasSection (Described q) = hasOwnSection q
    children (Described q) = referencedTypes q

-- Instances for common base types, so that a type with a field of one of them
-- can derive its own instances. Each describes the type in a short plain
-- sentence. They set 'hasOwnSection' to 'False': they need no section, as their
-- 'describeType' is a sentence that the types using them already quote.

instance Describable Text where
  describeType _ = "A piece of text."
  hasOwnSection _ = False

instance Describable Int where
  describeType _ = "A whole number."
  hasOwnSection _ = False

instance Describable Integer where
  describeType _ = "A whole number."
  hasOwnSection _ = False

instance Describable Int64 where
  describeType _ = "A whole number."
  hasOwnSection _ = False

instance Describable Word where
  describeType _ = "A non-negative whole number."
  hasOwnSection _ = False

instance Describable Natural where
  describeType _ = "A non-negative whole number."
  hasOwnSection _ = False

instance Describable Double where
  describeType _ = "A number, possibly with a fractional part."
  hasOwnSection _ = False

instance Describable Float where
  describeType _ = "A number, possibly with a fractional part."
  hasOwnSection _ = False

instance Describable Bool where
  describeType _ = "A truth value: true or false."
  hasOwnSection _ = False

instance Describable Char where
  describeType _ = "A single character."
  hasOwnSection _ = False

instance Describable UTCTime where
  describeType _ = "A point in time, in UTC."
  hasOwnSection _ = False

instance Describable Day where
  describeType _ = "A calendar date."
  hasOwnSection _ = False

-- The containers set 'hasOwnSection' to 'False' like the base types: the types
-- using them already quote their 'describeType'.

-- | A list, described through its element type.
instance (Describable a) => Describable [a] where
  describeType _ = "A list of values of the following type: " <> describeType (Proxy @a)
  referencedTypes _ = reach @a
  hasOwnSection _ = False

-- | A non-empty list, described through its element type.
instance (Describable a) => Describable (NonEmpty a) where
  describeType _ = "A non-empty list of values of the following type: " <> describeType (Proxy @a)
  referencedTypes _ = reach @a
  hasOwnSection _ = False

-- | A set, described through its element type.
instance (Describable a) => Describable (Set a) where
  describeType _ = "A set of distinct values of the following type: " <> describeType (Proxy @a)
  referencedTypes _ = reach @a
  hasOwnSection _ = False

-- | An optional value, described through its element type.
instance (Describable a) => Describable (Maybe a) where
  describeType _ = "A value that may be absent (null), and otherwise of the following type: " <> describeType (Proxy @a)
  referencedTypes _ = reach @a
  hasOwnSection _ = False

{- | Forwards to the wrapped type.

These two instances (this one and the one for 'Data.Shroom.Class.Surveyable.Surveyable') let
@deriving via t'Generically' X instance Promptable X@
(<https://hackage.haskell.org/package/shroom/docs/Control-Monad-Prompt-Promptable.html#t:Promptable Promptable>
is in the @shroom@ package) find the superclass instances it needs: a @deriving via@
coerces only the class's own method. They live with their classes, so they
are not orphans.

'ToJSON' for @t'Generically' a@ is @aeson@'s own, which is always the
"GHC.Generics"-based encoding with default options, hence the extra context
(satisfied wherever @a@ derives t'GHC.Generics.Generic').
-}
instance (Describable a, ToJSON (Generically a)) => Describable (Generically a) where
  describeType _ = describeType (Proxy @a)

  -- Like a container, but transparent: @a@ is the type being described, so it
  -- must not appear as a section of its own under it ('reach' would list it).
  -- The three methods below are the contract of a transparent newtype wrapper, see
  -- 'describedIdentity'.
  referencedTypes _ = referencedTypes (Proxy @a)
  hasOwnSection _ = False
  describedIdentity _ = describedIdentity (Proxy @a)
