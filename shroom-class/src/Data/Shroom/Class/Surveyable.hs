{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Data.Shroom.Class.Surveyable
Description : The class for a type's properties and examples, and the rendering of a type for the model.

The class 'Surveyable', with which a type states the properties its values must
satisfy and gives example values, and 'Data.Shroom.Class.Surveyable.description', which renders a type for
the model from its 'Describable' and 'Surveyable' instances. The instances for
the base types, the containers and t'Generically' live here with the class, so
that none of them is an orphan.

"Data.Shroom.Class" re-exports everything here.
-}
module Data.Shroom.Class.Surveyable (
  -- * Surveyable
  Surveyable (..),
  typeProperties,

  -- * Property machinery

  -- ** Lifting element properties into containers
  Every (..),
  everyHolds,
  describeEvery,

  -- ** Structural properties
  Structural,
  PropertyOf,
  structuralHolds,
  describeStructural,
  fieldNameAt,

  -- ** The recursion check
  NoStructuralLoop,
  PropertyNotOnPath,

  -- ** Defaults of the methods of Surveyable
  PropertyDefault (..),

  -- * Rendering a type for the model
  description,
  annotateFieldTypes,
) where

-- base
import Data.Int (Int64)
import Data.Kind (Constraint, Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (type (||))
import Data.Type.Equality (type (==))
import Data.Typeable (Typeable, typeRep)
import Data.Void (Void, absurd)
import GHC.Generics (Generically (..))
import GHC.TypeLits (ErrorMessage (..), KnownSymbol, Symbol, TypeError, symbolVal)
import Numeric.Natural (Natural)

-- containers
import Data.Set (Set)

-- text
import Data.Text (Text)
import Data.Text qualified as T

-- aeson
import Data.Aeson (ToJSON, Value (..), encode, toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM

-- text
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy.Encoding (decodeUtf8)

-- openapi3
import Data.OpenApi (ToSchema, toSchema)

-- time
import Data.Time (Day, UTCTime)

-- universe-base
import Data.Universe.Class (Finite (..), Universe (..))

-- generics-sop
import Generics.SOP (All, All2, Code, ConstructorInfo (..), FieldInfo (..), Generic, HasDatatypeInfo (..), I (..), K (..), NP (..), NS (..), SList (..), constructorInfo, constructorName, from, hcollapse, hmap, lengthSList, sList, unSOP)

-- shroom-class
import Data.Shroom.Class.Describable
import Data.Shroom.Class.PropertyCheck (PropertyCheck (..), propertyLines)

{- | A class for the properties that a value of your type must satisfy beyond
its shape, together with example values.

A property is a statement about a value that the model is told and that is
checked on the parsed answer. This is the main user-filled class. If your type
has no properties to satisfy beyond those of its fields, write a bare
@instance Surveyable@ and fill in nothing. The sections below say what each
other choice of 'Property' type means. They continue one type, a hotel booking
with a guest:

@
-- | A guest staying a number of nights.
data Booking = Booking { bookingGuest :: Guest, bookingNights :: Int }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, SOP.Generic, SOP.HasDatatypeInfo)

\$(deriveDescribable ''Booking)
@

== The default: the properties of the fields

'Property' defaults to @t'Structural' Booking@, and 'propertyHolds' and
'describeProperties' default to 'structuralHolds' and 'describeStructural'.
These enforce the properties of the fields of the type. So with

@
instance Surveyable Booking
@

every property of @Guest@ is a property of @Booking@. The model is told about it, and
it is checked on the parsed answer. The default needs the @generics-sop@
classes t'Generics.SOP.Generic' and t'Generics.SOP.HasDatatypeInfo' for your type, both derivable
(@deriving anyclass@) from t'GHC.Generics.Generic'. Each type of a field
needs a 'Surveyable' instance of its own.

== Opting out: @type Property Booking = Void@

If you don't require the type to fulfil any properties, not even those of its
fields, write

@
instance Surveyable Booking where
  type Property Booking = Void
@

and nothing else: 'propertyHolds' and 'describeProperties' are then filled in
(vacuously) as well. This needs neither the @generics-sop@ instances for your
type nor 'Surveyable' instances for its fields.

== A custom 'Property' replaces the default

If you require a property of your own, name a 'Property' type for it. Say a
booking is for at least one night:

@
data BookingProperty = AtLeastOneNight
  deriving (Bounded, Enum, Universe, Finite)

instance Surveyable Booking where
  type Property Booking = BookingProperty
  propertyHolds booking AtLeastOneNight = bookingNights booking >= 1
  describeProperties _ AtLeastOneNight = Just \"A booking is for at least one night.\"
@

This replaces the default entirely: the properties of the fields are neither
told to the model nor checked. (A @Booking@ with a property of its own loses the
properties of its @Guest@ this way.) A custom 'Property' also needs __both__
'propertyHolds' and 'describeProperties' written out. Leaving one out is a
compile error naming 'PropertyDefault' (@No instance for ‘PropertyDefault
BookingProperty Booking’@), not a silent default of 'True' or 'Nothing'.

To keep the properties of the fields next to your own, combine the two with
'Either' and hand the structural half to 'structuralHolds' and
'describeStructural':

@
instance Surveyable Booking where
  type Property Booking = Either BookingProperty (Structural Booking)
  propertyHolds booking (Left AtLeastOneNight) = bookingNights booking >= 1
  propertyHolds booking (Right p) = structuralHolds booking p
  describeProperties _ (Left AtLeastOneNight) = Just \"A booking is for at least one night.\"
  describeProperties proxy (Right p) = describeStructural proxy p
@

All four equations are needed, or the instance is an incomplete pattern match.
'Either' lists the type's own properties (@Left@) before those of the fields
(@Right@), in the prompt and in the order of repair.

== Container fields have their elements' properties

If a field of your type is a list, a 'NonEmpty', a 'Set' or a 'Maybe', then
under a bare instance the properties of its elements are properties of the
whole value. A @[Speaker]@ field contributes every property of @Speaker@: the
model is told it under a label, \"Every element\", and every element is
checked. A @Maybe Name@ field does the same under the label \"If present\", and
holds vacuously for 'Nothing'. The element type needs a 'Surveyable' instance,
not only a 'Describable' one. A container of your own can have the same
behaviour with one @deriving via@ line, see t'Every'.

== Recursive types

A type that is directly or mutually recursive must not use the structural
default. \"Directly recursive\" means a field of its own type, also under a
list, 'NonEmpty', 'Set' or 'Maybe', like the @Neg Expr@ in @data Expr = Lit Int
| Neg Expr@ or the @[Tree]@ in @data Tree = Node [Tree]@, since a container has
its element's properties. \"Mutually recursive\" means the same through another
type's bare instance, or through a polymorphic type instantiated at the
recursive one. A bare @instance Surveyable Expr@ is a compile error that names
the type and the opt-out, because the properties of @Expr@ contain the
properties of @Expr@, and listing them would never end. Only a cycle is
rejected: two fields of one type are fine. 'NoStructuralLoop' is the check. Opt out on the recursive
type with @type Property Expr = Void@, or give it a custom 'Property' that does
not contain @t'Structural' Expr@.

To keep the other properties of a recursive type, name the properties of its
other fields and check the recursive field with 'everyHolds'. A section of a
report has a title and subsections:

@
data Section = Section { heading :: Title, subsections :: [Section] }

instance Surveyable Section where
  type Property Section = TitleProperty
  propertyHolds section p = propertyHolds (heading section) p && everyHolds (subsections section) p
  describeProperties _ = describeProperties $ Proxy \@Title
@

The properties of the @Title@ are now the properties of the @Section@. They are
checked on the heading and, recursively, on every subsection, which ends on a
finite value. Name the concrete property type of @Title@ here, not @Property
Title@, which needs @UndecidableInstances@ in your module.

== A field of a type without shroom classes

If a field of your type has a type without 'Describable' and 'Surveyable'
instances, such as a type from a third-party package, a bare instance does not
compile. For a record

@
data Hotel = Hotel { hotelName :: Text, hotelVersion :: Version }
@

with the field type @Version@ from "Data.Version", GHC reports at
@instance Surveyable Hotel@

@
No instance for ‘Surveyable Version’
  arising from the superclasses of an instance declaration
In the instance declaration for ‘Surveyable Hotel’
@

and @\$(deriveDescribable ''Hotel)@ reports @No instance for ‘Describable
Version’@ at its splice. Either give the field type its own instances, or a
@newtype@ around it to avoid an orphan instance. Or opt out on the enclosing
type with @type Property Hotel = Void@, as in the section \"Opting out\" above. That removes the 'Surveyable' error only, as
'Data.Shroom.Class.TH.deriveDescribable' still needs a 'Describable' instance for the field type.
-}
class (Describable a, Finite (Property a)) => Surveyable a where
  {- | The type of properties for @a@, which must have a 'Finite' instance.
    Defaults to @t'Structural' a@, the properties of @a@'s fields; see the
    class for the other choices.
  -}
  type Property a :: Type

  type Property a = Structural a

  {- | Whether the property holds for the value, used to validate a parsed
    response. Written out unless 'Property' is its default or 'Void'.

    Hint: If you have an "informal" property (like "is an english name")
    that can't be easily checked with code,
    you can still include it in 'describeProperties' and return 'True' here.
  -}
  propertyHolds :: a -> Property a -> Bool
  default propertyHolds :: (PropertyDefault (Property a) a) => a -> Property a -> Bool
  propertyHolds = defaultHolds

  {- | Human-readable description of a property, used in the prompt, or
    'Nothing' for none. A property without a description is still checked
    by 'propertyHolds', but the model is not told what to aim at, so it meets
    the property only by chance, and the repair turn cannot say which property
    broke. Describe every property you check, unless the model meets it anyway.
    Written out unless 'Property' is its default or 'Void'.
  -}
  describeProperties :: Proxy a -> Property a -> Maybe Text
  default describeProperties :: (PropertyDefault (Property a) a) => Proxy a -> Property a -> Maybe Text
  describeProperties = defaultDescribe

  {- | Representative example values, included in the prompt when non-empty, in
    the order given. They are neither sorted nor deduplicated, and need no
    'Ord'. Defaults to none.
  -}
  examples :: Proxy a -> [a]
  examples _ = []

{- | Every property of @a@ as a t'PropertyCheck': one entry per element of
'universeF' of 'Property', in its order, with the description
'describeProperties' gives and the check 'propertyHolds' makes.
-}
typeProperties :: forall a. (Surveyable a) => [PropertyCheck a]
typeProperties = [PropertyCheck (describeProperties (Proxy @a) p) (`propertyHolds` p) | p <- universeF @(Property a)]

-- Instances for common base types, so that a type with a field of one of them
-- can derive its own instances. They have no properties: 'Property' is 'Void',
-- written out explicitly.

instance Surveyable Text where
  type Property Text = Void

instance Surveyable Int where
  type Property Int = Void

instance Surveyable Integer where
  type Property Integer = Void

instance Surveyable Int64 where
  type Property Int64 = Void

instance Surveyable Word where
  type Property Word = Void

instance Surveyable Natural where
  type Property Natural = Void

instance Surveyable Double where
  type Property Double = Void

instance Surveyable Float where
  type Property Float = Void

instance Surveyable Bool where
  type Property Bool = Void

instance Surveyable Char where
  type Property Char = Void

instance Surveyable UTCTime where
  type Property UTCTime = Void

instance Surveyable Day where
  type Property Day = Void

-- | A list has the properties of its elements, checked on every element.
deriving via (Every "Every element" [] a) instance (Surveyable a) => Surveyable [a]

-- | A non-empty list has the properties of its elements, checked on every element.
deriving via (Every "Every element" NonEmpty a) instance (Surveyable a) => Surveyable (NonEmpty a)

-- | A set has the properties of its elements, checked on every element.
deriving via (Every "Every element" Set a) instance (Surveyable a) => Surveyable (Set a)

-- | An optional value has the properties of its element, checked if it is present.
deriving via (Every "If present" Maybe a) instance (Surveyable a) => Surveyable (Maybe a)

-- | Forwards to the wrapped type, see the 'Describable' instance.
instance (Surveyable a, ToJSON (Generically a)) => Surveyable (Generically a) where
  type Property (Generically a) = Property a
  propertyHolds (Generically x) = propertyHolds x
  describeProperties _ = describeProperties (Proxy @a)
  examples _ = Generically <$> examples (Proxy @a)

{- | A container @f a@ with the properties of its element @a@, for a container
of your own. The model is told each property under the label @label@, and it
is checked on every element, vacuously for an empty container and for
'Nothing'. The instances for lists, 'NonEmpty', 'Set' and 'Maybe' are derived
through it.

A 'Foldable' container of your own gets the same with one line. A roster of
entries, with a 'Describable' instance of its own:

@
deriving via (Every \"Every entry\" Roster a) instance (Surveyable a) => Surveyable (Roster a)
@

This needs @DerivingVia@, and @UndecidableInstances@ since the derived
'Property' is a type family application. A field of type @Roster Speaker@ then
contributes the properties of @Speaker@ to the structural default of the type
that holds it. A type recursive through such a container needs the opt-out that
'Surveyable' describes for recursive types. Without it, the bare instance is a
compile error.

'everyHolds' and 'describeEvery' are the pair behind it. They also lift the
element's properties into a custom 'Property', as one side of an 'Either', when
a container has properties of its own besides those of its elements:

@
instance Surveyable Speakers where
  type Property Speakers = Either SpeakersProperty SpeakerProperty
  propertyHolds s (Left SpeakersBetween3And10) = ...
  propertyHolds s (Right p) = everyHolds (speakers s) p
  describeProperties _ (Left SpeakersBetween3And10) = ...
  describeProperties _ (Right p) = describeEvery \"Every speaker\" (Proxy \@Speaker) p
@

In the @type Property@ instance, name the element's concrete property type (here
@SpeakerProperty@) rather than writing @Property Speaker@: GHC rejects the
latter without @UndecidableInstances@, as a type family application is no
smaller than the instance's own left-hand side. Do not combine such a lift with
@t'Structural' X@ for a container field of @X@ whose element properties it
lifts. The structural default already tells and checks them, so they would be
told and checked twice.
-}
newtype Every (label :: Symbol) (f :: Type -> Type) (a :: Type)
  = -- | Wraps the container.
    Every (f a)

-- A transparent wrapper: it describes the container @f a@ and is never shown to
-- the model, since only the type that 'description' is asked for is described,
-- here the derived instance's own type. It exists as the superclass of the
-- 'Surveyable' instance.
instance (Describable (f a), Typeable label, Typeable f, Typeable a) => Describable (Every label f a) where
  describeType _ = describeType (Proxy @(f a))
  referencedTypes _ = referencedTypes (Proxy @(f a))
  hasOwnSection _ = False
  describedIdentity _ = describedIdentity (Proxy @(f a))

deriving newtype instance (ToJSON (f a)) => ToJSON (Every label f a)

-- | The properties of @a@, checked on every element.
instance (KnownSymbol label, Foldable f, Surveyable a, Describable (Every label f a)) => Surveyable (Every label f a) where
  type Property (Every label f a) = Property a
  propertyHolds (Every xs) = everyHolds xs
  describeProperties _ = describeEvery (T.pack (symbolVal (Proxy @label))) (Proxy @a)

{- | Check that one of an element type's properties holds for every element
of a container, vacuously for an empty one and for 'Nothing'. The partner of
'describeEvery', and what t'Every' uses.
-}
everyHolds :: (Foldable f, Surveyable a) => f a -> Property a -> Bool
everyHolds xs p = all (`propertyHolds` p) xs

{- | Describe an element's property as a property of every element of a
container, the partner of 'everyHolds'. Returns 'Nothing' when the element has no
description for the property, so a container tells nothing where its element
tells nothing. The instances of the containers use the label \"Every element\"
and, for 'Maybe', \"If present\", through t'Every'.
-}
describeEvery ::
  (Surveyable a) =>
  {- | The label for the elements. It is joined to the element's own description with
  a colon, so @\"Every speaker\"@ turns \"The speaker's last name must not be
  empty.\" into \"Every speaker: The speaker's last name must not be empty.\".
  -}
  Text ->
  Proxy a ->
  Property a ->
  Maybe Text
describeEvery label p prop = (\d -> label <> ": " <> d) <$> describeProperties p prop

{- | The properties of one field type @x@, wrapped in a newtype so that a
sum over fields ('NS') can carry them. A data type rather than a type family
application, which a partially applied 'Property' could not be.
-}
newtype PropertyOf x = PropertyOf (Property x)

deriving instance (Eq (Property x)) => Eq (PropertyOf x)

deriving instance (Show (Property x)) => Show (PropertyOf x)

{- | The properties of a type that follow from its structure: the properties of
every field of every constructor, each a property of the field's own type.

A t'Structural' value picks a constructor of @a@, then one of that
constructor's fields, then one of the properties of the field's type. It is the
default 'Property' of 'Surveyable', where its use and requirements are
explained. It is a newtype, not a type family, so that naming it as a
'Property' needs no @UndecidableInstances@ in the user's module.

Its 'Universe' lists every field property of every constructor, in
constructor and then field order. A constructor without fields, and a field
whose own 'Property' is empty, contribute nothing.

A type recursive through its own structural properties has no finite
'Universe', so its bare @instance Surveyable@ is a compile error, see
'NoStructuralLoop'. Code generic over @t'Structural' a@ that lists its
properties needs @'Finite' (t'Structural' a)@ in its context.
-}
newtype Structural a = Structural (NS (NS PropertyOf) (Code a))

deriving instance (Eq (NS (NS PropertyOf) (Code a))) => Eq (Structural a)

deriving instance (Show (NS (NS PropertyOf) (Code a))) => Show (Structural a)

instance (All2 Surveyable (Code a), NoStructuralLoop a) => Universe (Structural a) where
  universe = Structural <$> universeConstructors

{- | The structural properties are finitely many, as the 'Property' of each field
is 'Finite' and the type does not recur through them, see 'NoStructuralLoop'.
-}
instance (All2 Surveyable (Code a), NoStructuralLoop a) => Finite (Structural a)

universeConstructors :: forall xss. (All2 Surveyable xss) => [NS (NS PropertyOf) xss]
universeConstructors = case sList :: SList xss of
  SNil -> []
  SCons -> (Z <$> universeFields) ++ (S <$> universeConstructors)

universeFields :: forall xs. (All Surveyable xs) => [NS PropertyOf xs]
universeFields = case sList :: SList xs of
  SNil -> []
  SCons -> (Z . PropertyOf <$> universeF) ++ (S <$> universeFields)

{- | Check a structural property of a value.

A property of constructor @c@, field @f@ holds vacuously (as in 'everyHolds')
for a value built with a different constructor than @c@. For a value built
with @c@, it holds exactly when the field's own 'propertyHolds' does.
-}
structuralHolds :: (Generic a, All2 Surveyable (Code a)) => a -> Structural a -> Bool
structuralHolds x (Structural p) = holdsConstructor (unSOP (from x)) p

holdsConstructor :: (All2 Surveyable xss) => NS (NP I) xss -> NS (NS PropertyOf) xss -> Bool
holdsConstructor (Z vs) (Z ps) = holdsField vs ps
holdsConstructor (S vs) (S ps) = holdsConstructor vs ps
holdsConstructor _ _ = True

holdsField :: (All Surveyable xs) => NP I xs -> NS PropertyOf xs -> Bool
holdsField (I v :* _) (Z (PropertyOf p)) = propertyHolds v p
holdsField (_ :* vs) (S ps) = holdsField vs ps
holdsField Nil p = case p of {}

{- | Describe a structural property: the field's own 'describeProperties',
prefixed with where it lives.

* A record field is named @Field lastName: …@, a positional one by its
  position and constructor, @Field 2 of Pair: …@.
* For a type with several constructors, the constructor is named as well:
  @Constructor FruitApple, field kernels: …@ or
  @Constructor FruitBanana, field 1: …@.

'Nothing' exactly when the field's own description of the property is.
-}
describeStructural :: forall a. (HasDatatypeInfo a, All2 Surveyable (Code a)) => Proxy a -> Structural a -> Maybe Text
describeStructural _ (Structural p) = describeConstructor multi (constructorInfo (datatypeInfo (Proxy @a))) p
  where
    multi = lengthSList (Proxy @(Code a)) > 1

describeConstructor :: (All2 Surveyable xss) => Bool -> NP ConstructorInfo xss -> NS (NS PropertyOf) xss -> Maybe Text
describeConstructor multi (c :* _) (Z ps) = describeField prefix 0 ps
  where
    conName = T.pack (constructorName c)
    prefix i = case fieldNameAt i c of
      Just name
        | multi -> "Constructor " <> conName <> ", field " <> name
        | otherwise -> "Field " <> name
      Nothing
        | multi -> "Constructor " <> conName <> ", field " <> T.pack (show (i + 1))
        | otherwise -> "Field " <> T.pack (show (i + 1)) <> " of " <> conName
describeConstructor multi (_ :* cs) (S ps) = describeConstructor multi cs ps
describeConstructor _ Nil p = case p of {}

describeField :: (All Surveyable xs) => (Int -> Text) -> Int -> NS PropertyOf xs -> Maybe Text
describeField prefix i (Z p) = (\d -> prefix i <> ": " <> d) <$> describeOne p
describeField prefix i (S ps) = describeField prefix (i + 1) ps

describeOne :: forall x. (Surveyable x) => PropertyOf x -> Maybe Text
describeOne (PropertyOf p) = describeProperties (Proxy @x) p

-- | The name of the record field at a position, 'Nothing' for a positional constructor.
fieldNameAt ::
  -- | The position of the field, counting from 0.
  Int ->
  ConstructorInfo xs ->
  Maybe Text
fieldNameAt i (Record _ fields) = case drop i (hcollapse (hmap (\(FieldInfo name) -> K (T.pack name)) fields)) of
  name : _ -> Just name
  [] -> Nothing
fieldNameAt _ _ = Nothing

{- | Rejects, at compile time, a type @a@ whose structural 'Property' would
enumerate itself: the constraint of the 'Universe' and 'Finite' instances of
@'Structural' a@, so that a bare @instance Surveyable a@ for such a type does not
compile. See the recursion section in 'Surveyable' for what to write instead.

It walks 'Code' of @a@: for each field type @x@ it looks at @'Property' x@ and,
at each @'Structural' y@ in it (both sides of an 'Either', and a container's
'Property' is its element's), walks @y@ in turn. Meeting a type that is already
on the path from the root to the field being looked at is a 'TypeError'. The
path is extended on descent and not shared between sibling fields, so two fields
of one structural type (a diamond) are accepted and only a real cycle is not. A
'Property' holding no @'Structural' y@ ('Void', an enumeration, a custom type)
ends the walk, which is what the opt-out @type Property X = Void@ relies on.

Generic code over @'Structural' a@ needs the constraint in its context: write
@'Finite' ('Structural' a)@ (or just this constraint) next to @'All2' 'Surveyable'
('Code' a)@.
-}
type NoStructuralLoop (a :: Type) = NotOnPath '[] a

{- | The walk below @a@, given the types on the path from the root to @a@'s
parent, in the order they were met.
-}
type family NotOnPath (path :: [Type]) (a :: Type) :: Constraint where
  NotOnPath path a = NotOnPathIf (ElemOf a path) path a

-- | Whether a type is in a list of types, by type equality.
type family ElemOf (x :: Type) (xs :: [Type]) :: Bool where
  ElemOf x '[] = 'False
  ElemOf x (y ': ys) = (x == y) || ElemOf x ys

type family NotOnPathIf (onPath :: Bool) (path :: [Type]) (a :: Type) :: Constraint where
  NotOnPathIf 'True path a =
    TypeError
      ( 'ShowType a
          ':<>: 'Text " is recursive through its structural properties, which would never end."
          ':$$: 'Text "Give it `type Property "
          ':<>: 'ShowType a
          ':<>: 'Text " = Void`, which drops the properties of its other fields too,"
          ':$$: 'Text "or a `Property` that does not contain `Structural "
          ':<>: 'ShowType a
          ':<>: 'Text "`."
          ':$$: 'Text "The recursion section of `Surveyable` shows how to keep the properties of its other fields."
      )
  NotOnPathIf 'False path a = ConstructorsNotOnPath (a ': path) (Code a)

type family ConstructorsNotOnPath (path :: [Type]) (xss :: [[Type]]) :: Constraint where
  ConstructorsNotOnPath path '[] = ()
  ConstructorsNotOnPath path (xs ': xss) = (FieldsNotOnPath path xs, ConstructorsNotOnPath path xss)

type family FieldsNotOnPath (path :: [Type]) (xs :: [Type]) :: Constraint where
  FieldsNotOnPath path '[] = ()
  FieldsNotOnPath path (x ': xs) = (PropertyNotOnPath path (Property x), FieldsNotOnPath path xs)

{- | The step of the walk at one field's 'Property' @p@: at a @'Structural' y@
(and on both sides of an 'Either') the walk goes on, anywhere else it ends.

A class with an incoherent catch-all instance rather than a closed type family
with a catch-all equation, because @p@ is often @'Property' b@ for a type
variable @b@, as in @instance ('Surveyable' c, 'Surveyable' g) => 'Surveyable'
(Node c g)@. A type family equation does not fire on such a stuck argument, so
the instance would not compile, while the incoherent instance is picked there. It
cannot be picked wrongly for a concrete @p@: for @'Structural' y@ and @'Either' l
r@ the more specific instances win, and for a stuck @p@ there is nothing to
check yet. The check is made where the type variable is instantiated, as the
walk goes on from the instance of the instantiated type.
-}
class PropertyNotOnPath (path :: [Type]) (p :: Type)

instance {-# INCOHERENT #-} PropertyNotOnPath path p

instance (NotOnPath path y) => PropertyNotOnPath path (Structural y)

instance (PropertyNotOnPath path l, PropertyNotOnPath path r) => PropertyNotOnPath path (Either l r)

{- | A class for those property types that have default 'propertyHolds' and
'describeProperties' implementations.

Exported only because GHC names it in the error for a custom 'Property' whose
instance leaves 'propertyHolds' or 'describeProperties' out, see 'Surveyable'.
Do not write instances of this class.
-}
class PropertyDefault p a where
  -- | The default 'propertyHolds'.
  defaultHolds :: a -> p -> Bool

  -- | The default 'describeProperties'.
  defaultDescribe :: Proxy a -> p -> Maybe Text

-- | No properties: nothing to check, nothing to describe.
instance PropertyDefault Void a where
  defaultHolds _ = absurd
  defaultDescribe _ = absurd

-- | The properties of the fields, see t'Structural'.
instance (Generic a, HasDatatypeInfo a, All2 Surveyable (Code a)) => PropertyDefault (Structural a) a where
  defaultHolds = structuralHolds
  defaultDescribe = describeStructural

{- | Render a type for the model: its description, its properties and its
example values, if any.

The text goes to the model next to the JSON schema;
<https://hackage.haskell.org/package/shroom/docs/Control-Monad-Prompt-Effect.html#v:runPrompt runPrompt>
(from the @shroom@ package) sends it as the prompt text. Field descriptions are annotated
with their JSON types, see 'annotateFieldTypes'.

After the examples comes a section with the 'describeType' of every type the
requested type reaches through 'referencedTypes', see 'Describable'. Each type
is listed once, told apart by its t'Data.Typeable.TypeRep' (so @Choice Fuel@ and @Choice Phase@
are two types), breadth first and in the order 'referencedTypes' lists them,
and never the requested type itself, also when it is recursive. The section is
absent when nothing is reachable.
-}
description :: forall a. (Surveyable a, ToSchema a) => Proxy a -> Text
description p =
  T.unlines $
    [ ""
    , "Produce a value of the following type:"
    , annotateFieldTypes (toJSON (toSchema p)) (describeType p)
    ]
      <> propSection
      <> examplesSection
      <> reachableSection
  where
    reachable = reachableTypes p
    reachableSection
      | null reachable = []
      | otherwise =
          "The types above refer to the following types:"
            : concatMap (\(Described q) -> ["", T.pack (show (typeRep q)) <> ":", describeType q]) reachable
    propLines = propertyLines (typeProperties @a)
    propSection
      | null propLines = []
      | otherwise = "The following properties MUST hold in your response:" : propLines
    examplesSection
      | null (examples p) = []
      | otherwise =
          "Example valid JSON responses:"
            : (toStrict . decodeUtf8 . encode <$> examples p)

{- | Annotate each field line of a type description with its JSON type.

For each line @- fieldName: doc@ in the description, look up @fieldName@ in the
@properties@ map of the schema and insert the JSON type in parentheses:
@- fieldName (string): doc@. Lines that do not match the pattern or lack a
known type are left unchanged.
-}
annotateFieldTypes ::
  -- | The OpenAPI schema of the type.
  Value ->
  -- | The description of the type, as 'describeType' gives it.
  Text ->
  Text
annotateFieldTypes schema = T.unlines . fmap annotateLine . T.lines
  where
    -- Extract {"fieldName": {"type": "..."}} from the schema
    schemaProps :: KM.KeyMap Value
    schemaProps = case schema of
      Object km -> case KM.lookup "properties" km of
        Just (Object props) -> props
        _ -> KM.empty
      _ -> KM.empty

    fieldType :: Text -> Text
    fieldType fieldName = case KM.lookup (Key.fromText fieldName) schemaProps of
      Just (Object fp) -> case KM.lookup "type" fp of
        Just (String t) -> t
        _ -> typeFromRef fp
      _ -> ""

    -- For $ref fields (nested objects), there's no "type" key but we can say "object"
    typeFromRef :: KM.KeyMap Value -> Text
    typeFromRef fp
      | KM.member "$ref" fp = "object"
      | otherwise = ""

    annotateLine :: Text -> Text
    annotateLine line = case T.stripPrefix "- " line of
      Nothing -> line
      Just rest ->
        let (fieldName, afterColon) = T.breakOn ":" rest
            trimmed = T.strip fieldName
            t = fieldType trimmed
         in if T.null t || T.null afterColon
              then line
              else "- " <> trimmed <> " (" <> t <> ")" <> afterColon
