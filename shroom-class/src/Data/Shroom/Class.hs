{- |
Module      : Data.Shroom.Class
Description : Describe a Haskell type, its properties and its examples to a language model.

Classes that describe a Haskell type, its properties and its examples to a
language model. They live in a package of their own, with no dependency on
<https://hackage.haskell.org/package/effectful effectful> or on the rest of
<https://hackage.haskell.org/package/shroom shroom>, so that the module that
defines a type can carry its instances without pulling in an HTTP client or an
effect system.

'Describable' gives a type a one-sentence description and lists the types it
refers to. 'Surveyable' builds on it with properties that a value of the type
must satisfy, and with example values. 'Data.Shroom.Class.Surveyable.description' renders a type from both
for a model; the @shroom@ package checks the model's answer against the
properties.

To turn a 'Surveyable' type into a prompt, give it an instance of
<https://hackage.haskell.org/package/shroom/docs/Control-Monad-Prompt-Promptable.html#t:Promptable Promptable>
from
<https://hackage.haskell.org/package/shroom/docs/Control-Monad-Prompt-Promptable.html Control.Monad.Prompt.Promptable>.

Every 'Surveyable' instance states its 'Property' type, as there is no default.
The common choice is t'Structural', the properties of the fields: the properties
of every field's own type become properties of the whole value. For a user type
this takes a description derived from the Haddock comments (see
"Data.Shroom.Class.TH"), the @generics-sop@ classes, and one line in the
instance:

@
-- | A user with a name and an email address.
data User = User { userName :: Text, userEmail :: Text }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, SOP.Generic, SOP.HasDatatypeInfo)

\$(deriveDescribable ''User)

instance Surveyable User where
  type Property User = Structural User
@

Here @SOP@ is "Generics.SOP". A type with properties of its own, or none at
all, names a 'Property' type instead, see 'Surveyable'.

Each class has a module of its own, "Data.Shroom.Class.Describable" and
"Data.Shroom.Class.Surveyable", and "Data.Shroom.Class.PropertyCheck" holds a
property as a value. This module re-exports all three, so one import of it is
enough.
-}
module Data.Shroom.Class (
  -- * The classes
  Describable (..),
  Surveyable (..),

  -- * Properties

  -- ** Structural properties
  Structural,
  structuralHolds,
  describeStructural,
  StandardProperties (..),
  PropertyOf,

  -- ** Properties as values
  PropertyCheck (..),
  typeProperties,
  propertyLines,

  -- * Helpers for hand-written instances
  Every (..),
  Described (..),
  reach,
  reachableTypes,
  everyHolds,
  describeEvery,

  -- * Rendering a type for the model
  description,
  annotateFieldTypes,
  fieldNameAt,
) where

import Data.Shroom.Class.Describable
import Data.Shroom.Class.PropertyCheck
import Data.Shroom.Class.Surveyable
