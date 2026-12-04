{-# LANGUAGE TemplateHaskell #-}

{- |
Module      : Data.Shroom.Class.TH
Description : Derive Describable instances from Haddock comments with Template Haskell.

Every type a user hands to a model needs a 'Describable' instance. Here most
users get it from one splice, with no instance to write by hand. Write a Haddock
comment on the type, on its constructors and on its fields. The splice reads
those comments. They become the description the model sees.

'deriveDescribable' generates a complete 'Describable' instance for a type that
is encoded with aeson's default options. 'deriveDescribableExp' generates the
'describeType' body alone, for a hand-written instance.

For a type that is encoded with its own aeson 'Options',
'deriveDescribableWithOptions' and 'deriveDescribableExpWithOptions' describe it
by the names the model writes. 'deriveJSONAndDescribable' derives the JSON
instances and the description from the same 'Options'.

The type's own module must be compiled with the @-haddock@ GHC flag, because the
splices read the Haddock comments from the compiler. See 'deriveDescribable'.
-}
module Data.Shroom.Class.TH (
  deriveDescribable,
  deriveDescribableWithOptions,
  deriveJSONAndDescribable,
  deriveDescribableExp,
  deriveDescribableExpWithOptions,
) where

-- aeson
import Data.Aeson (Options (..), defaultOptions)
import Data.Aeson.TH (deriveJSON)

-- base
import Data.Kind qualified as Kind
import Data.List (nub)
import Data.Typeable (Typeable)

-- template-haskell
import Language.Haskell.TH

-- text
import Data.Text (pack)

-- shroom
import Data.Shroom.Class (Describable (describeType, referencedTypes), reach)

{- | Generate a complete 'Describable' instance for a type: 'describeType' from
the type's Haddock comment, 'referencedTypes' from its fields. Use it when the
description needs no customising:

@
-- | A user with a name and an email address.
data User = User { userName :: Text, userEmail :: Text }

\$(deriveDescribable ''User)
@

This generates:

@
instance Describable User where
  describeType = \\_ -> pack "A user with a name and an email address.\\n..."
  referencedTypes _ = reach \@Text <> (reach \@Text <> mempty)
@

'referencedTypes' is the concatenation, in declaration order, of @'reach' \@t@ for
the type @t@ of every field of every constructor, record and positional alike. So
the types of the fields reach the model through 'Data.Shroom.Class.description':
each is described once, in a section after the examples, however often and however
deeply it is used.

__Every field type must have a 'Describable' instance__, from an earlier splice or
the same one; a field type without one is a compile-time error (\"No instance for
'Describable' …\"). Splice order therefore matters. Mutually recursive types
are derived in a single splice, @\$(concat \<$\> traverse deriveDescribable [''A, ''B])@; a
self-recursive type needs nothing special.

A parameterised type derives too, with one @'Describable' a@ constraint for each type
variable of kind t'Data.Kind.Type':

@
-- | One of two alternatives.
data Choice a = Pick a | Skip

\$(deriveDescribable ''Choice)
@

generates @instance ('Describable' a) => 'Describable' (Choice a)@, where a field of type
@a@ contributes @'reach' \@a@, so that @Choice Fuel@ makes @Fuel@ reachable.

A type variable of any other kind (a t'GHC.TypeLits.Symbol' or t'GHC.TypeLits.Nat' unit, a dimension, or an
unannotated phantom parameter, which GHC2024 makes poly-kinded) can never be the
type of a field, so it needs no 'Describable'. It is annotated with its kind in the
instance head and needs only 'Typeable', as does each kind variable its kind
mentions:

@
-- | An amount in some unit.
newtype Measure (unit :: Symbol) = Measure Double

-- | A value tagged by a phantom parameter.
newtype Tagged a = Tagged Double

\$(deriveDescribable ''Measure)
\$(deriveDescribable ''Tagged)
@

generates @instance 'Typeable' unit => 'Describable' (Measure (unit :: Symbol))@ and
@instance ('Typeable' k, 'Typeable' a) => 'Describable' (Tagged (a :: k))@. The
generated code uses type applications and the instance head's type
variables, so the module needs @TypeApplications@ and @ScopedTypeVariables@ (both
in @GHC2021@ and @GHC2024@).

To override 'describeType' manually, write the 'Describable' instance by hand.
You can use 'deriveDescribableExp' for the body, and modify it as needed, but
then also write 'referencedTypes'.

@
instance Describable MyType where
  describeType = \$(deriveDescribableExp ''MyType)
  referencedTypes _ = reach \@Inner
@

The module that declares the type must be compiled with the @-haddock@ GHC flag,
which GHC does not set by default. Add @ghc-options: -haddock@ to the
@.cabal@ stanza of the library, executable or test suite that holds the type. Without it,
GHC discards the comments and the splice fails with the error below.

__Error__: A compile-time error is raised if no Haddock documentation is found.

This describes the type by its Haskell names, as aeson's 'defaultOptions' encode
it. For a type that is encoded with other 'Options', use
'deriveDescribableWithOptions'. To derive the JSON instances with Template Haskell as
well, use 'deriveJSONAndDescribable', so that the description and the encoding cannot
disagree.
-}
deriveDescribable ::
  -- | The type to describe, as a quoted name such as @''User@.
  Name ->
  Q [Dec]
deriveDescribable = deriveDescribableWithOptions defaultOptions

{- | Generate a complete 'Describable' instance, as 'deriveDescribable' does, for a
type that is encoded with its own aeson 'Options'. Use it so that the description
names each constructor and field as the model must write it.

@
-- | A letter to a recipient.
data Letter = Letter
  { letterTo :: Text
  -- ^ Who receives the letter.
  , letterBody :: Text
  -- ^ The text of the letter.
  }

\$(deriveDescribableWithOptions letterOptions ''Letter)
@

With @letterOptions@ set to @defaultOptions {fieldLabelModifier = camelTo2 '_'}@,
the description lists @letter_to@ and @letter_body@. Where the name the model
writes differs from the Haskell name, the Haskell name follows it:
@- letter_to (Haskell field letterTo): Who receives the letter.@ Where the two
are equal, the line shows the name alone.

A constructor of a type with several constructors is listed by the
'constructorTagModifier' of the 'Options', and a documented record field by its
'fieldLabelModifier'. A positional field keeps its @field N@ label. With
'tagSingleConstructors', a type with a single constructor lists that constructor
by its tag too. The description lists names only. It does not show how the
'Options' lay out the JSON, so a field that 'unwrapUnaryRecords' leaves without a
key is still listed by name.

The splice applies the modifiers while the module compiles, so the 'Options'
value must come from another module, or be written inline in the splice, as for
aeson's own @deriveJSON@. Pass the same value that encodes the type.

If the JSON instances are derived with Template Haskell as well, use
'deriveJSONAndDescribable', which takes the 'Options' once for both. If the type is encoded
through aeson's generic encoding, pass this function the value given to
<https://hackage.haskell.org/package/aeson/docs/Data-Aeson.html#v:genericToJSON genericToJSON>
and to the other generic functions of the type.

Everything else is as for 'deriveDescribable'.
-}
deriveDescribableWithOptions ::
  -- | The aeson options the type is encoded with.
  Options ->
  -- | The type to describe, as a quoted name such as @''Letter@.
  Name ->
  Q [Dec]
deriveDescribableWithOptions opts name = do
  body <- deriveDescribableExpWithOptions opts name
  (typeVars, fieldTypes) <- getTypeShape name
  let describeTypeClause = ValD (VarP 'describeType) (NormalB body) []
      -- referencedTypes = \_ -> reach @T1 <> (reach @T2 <> (... <> mempty)),
      -- with no list literal, which OverloadedLists would make ambiguous
      referencedTypesBody =
        LamE
          [WildP]
          ( foldr
              (\fieldType rest -> InfixE (Just (AppTypeE (VarE 'reach) fieldType)) (VarE '(<>)) (Just rest))
              (VarE 'mempty)
              fieldTypes
          )
      referencedTypesClause = ValD (VarP 'referencedTypes) (NormalB referencedTypesBody) []
      -- A Type-kinded variable appears bare in the head and needs Describable. Any other variable
      -- is annotated with its kind in the head and needs only Typeable, as do the kind variables
      -- of those kinds (a poly-kinded `a :: k` needs `Typeable k` as well to be Typeable itself).
      headArg (v, Nothing) = VarT v
      headArg (v, Just kind) = SigT (VarT v) kind
      describableVars = [v | (v, Nothing) <- typeVars]
      kindVars =
        nub
          [ kv
          | (_, Just kind) <- typeVars
          , kv <- freeKindVars kind
          , kv `notElem` describableVars
          ]
      instanceHead = foldl AppT (ConT name) (headArg <$> typeVars)
      context =
        concat
          [ case mkind of
              Nothing -> [AppT (ConT ''Describable) (VarT v)]
              Just _ -> [AppT (ConT ''Typeable) (VarT v)]
          | (v, mkind) <- typeVars
          ]
          <> [AppT (ConT ''Typeable) (VarT kv) | kv <- kindVars]
  pure
    [ InstanceD
        Nothing
        context
        (AppT (ConT ''Describable) instanceHead)
        [describeTypeClause, referencedTypesClause]
    ]

-- | The type variables a kind mentions, each once, in order of appearance.
freeKindVars :: Kind -> [Name]
freeKindVars = nub . go
  where
    go (VarT v) = [v]
    go (AppT a b) = go a <> go b
    go (SigT t k) = go t <> go k
    go (ForallT _ _ t) = go t
    go (InfixT a _ b) = go a <> go b
    go _ = []

-- | The type variables and constructors of a data or newtype declaration; empty for any other declaration.
reifyCons :: Name -> Q ([TyVarBndr BndrVis], [Con])
reifyCons name = do
  info <- reify name
  pure $ case info of
    TyConI (DataD _ _ tvs _ cs _) -> (tvs, cs)
    TyConI (NewtypeD _ _ tvs _ c _) -> (tvs, [c])
    _ -> ([], [])

-- | The fields of a constructor in order: 'Just' the name for a record field, 'Nothing' for a positional one.
conFields :: Con -> [(Maybe Name, Type)]
conFields (NormalC _ bts) = [(Nothing, t) | (_, t) <- bts]
conFields (RecC _ vbts) = [(Just n, t) | (n, _, t) <- vbts]
conFields (InfixC (_, t1) _ (_, t2)) = [(Nothing, t1), (Nothing, t2)]
conFields (ForallC _ _ c) = conFields c
conFields (GadtC _ bts _) = [(Nothing, t) | (_, t) <- bts]
conFields (RecGadtC _ vbts _) = [(Just n, t) | (n, _, t) <- vbts]

{- | The type variables of a type, each with its kind unless that is @Type@ ('Nothing'),
and the types of all fields of all its constructors, in declaration order.
-}
getTypeShape :: Name -> Q ([(Name, Maybe Kind)], [Type])
getTypeShape name = do
  (binders, cons) <- reifyCons name
  pure (binderKind <$> binders, concatMap (fmap snd . conFields) cons)
  where
    binderKind (PlainTV v _) = (v, Nothing)
    binderKind (KindedTV v _ k)
      | isTypeKind k = (v, Nothing)
      | otherwise = (v, Just k)

    isTypeKind StarT = True
    isTypeKind (ConT k) = k == ''Kind.Type
    isTypeKind _ = False

{- | Derive the aeson instances of a type and its 'Describable' instance from one
'Options' value. Use it for a type whose JSON the model reads or writes, so that the
description and the encoding cannot disagree: the names the description lists are the
keys and tags the encoding writes.

@
-- | A letter to a recipient.
data Letter = Letter
  { letterTo :: Text
  -- ^ Who receives the letter.
  , letterBody :: Text
  -- ^ The text of the letter.
  }

\$(deriveJSONAndDescribable letterOptions ''Letter)
@

This generates the instances of aeson's
<https://hackage.haskell.org/package/aeson/docs/Data-Aeson-TH.html#v:deriveJSON deriveJSON>
for @letterOptions@, and the 'Describable' instance of 'deriveDescribableWithOptions' for the same
value. Both read the 'Options' while the module compiles, so the value must come from
another module, or be written inline in the splice. Every field type needs a
'Describable' instance, as for 'deriveDescribable'.

If the type is encoded through aeson's generic encoding instead, use
'deriveDescribableWithOptions' with the 'Options' value the encoding is given.
-}
deriveJSONAndDescribable ::
  -- | The aeson options the type is encoded with, and described by.
  Options ->
  -- | The type to derive the instances of, as a quoted name such as @''Letter@.
  Name ->
  Q [Dec]
deriveJSONAndDescribable opts name =
  (<>) <$> deriveJSON opts name <*> deriveDescribableWithOptions opts name

{- | Produce the 'describeType' method body for a type, using its Haddock
documentation comment.  Use this inside a manually written
'Describable' instance:

@
instance Describable MyType where
  describeType = \$(deriveDescribableExp ''MyType)
  referencedTypes _ = reach \@Inner
@

__This returns the 'describeType' body only.__ It does not collect the referenced types:
a hand-written instance must write 'referencedTypes' itself, or its field types are not
described to the model. For a record, write the @'reach' \@t@ of each of its field types,
as 'deriveDescribable' generates. A transparent newtype wrapper forwards to the wrapped type's
'referencedTypes' instead, see 'Describable'.

For a type with several constructors, each constructor is listed as
@- Constructor: doc@ (by name alone if undocumented), followed by its documented
fields indented beneath it.  For a single-constructor type, the constructor's own
doc, if any, is a line of its own right after the type's doc, and the documented
fields are listed directly.  A documented record field is listed as
@- fieldName: doc@, a documented positional field as @- field N: doc@ with @N@ counting
from 1; an undocumented field adds nothing.

Which Haddock layout documents what, for a constructor with positional fields (GHC's
rule for H98 constructors):

@
data Shape
  = -- | Documents the constructor Circle.
    Circle Double
  | Square Double -- ^ Documents the constructor Square, not its argument.
  | -- | Documents the constructor Rect.
    Rect
      Double
      -- ^ Documents the first argument of Rect.
      Double
      -- ^ Documents the second argument of Rect.
@

A one-line trailing comment after the constructor and all its arguments, as on
@Square@, documents the constructor (it renders as @- Square: doc@). A positional
argument's doc is collected only when the constructor has a leading Haddock comment
or each argument stands on a line of its own with its own trailing comment, as on
@Rect@, which renders its two arguments as @- field 1: …@ and @- field 2: …@. An
argument documented in any other way is not collected, because GHC does not attach
the comment to the argument. A leading comment on each argument (a Haddock comment on
the line above the argument's type) is collected the same way; this is the layout
that fourmolu rewrites the trailing comments into, and it renders unchanged.

Prefer 'deriveDescribable' for the common case where a full instance is needed.
For a type that is encoded with its own aeson 'Options', see
'deriveDescribableExpWithOptions'.
-}
deriveDescribableExp ::
  -- | The type to describe, as a quoted name such as @''MyType@.
  Name ->
  Q Exp
deriveDescribableExp = deriveDescribableExpWithOptions defaultOptions

{- | Produce the 'describeType' method body for a type that is encoded with its own
aeson 'Options', as 'deriveDescribableExp' does for one encoded with the defaults. Use
it inside a manually written 'Describable' instance, so that the description names each
constructor and field as the model must write it:

@
instance Describable Letter where
  describeType = \$(deriveDescribableExpWithOptions letterOptions ''Letter)
  referencedTypes _ = reach \@Text
@

The listing is that of 'deriveDescribableWithOptions', which also says where the
'Options' value must come from. As with 'deriveDescribableExp', the instance writes
'referencedTypes' itself.
-}
deriveDescribableExpWithOptions ::
  -- | The aeson options the type is encoded with.
  Options ->
  -- | The type to describe, as a quoted name such as @''Letter@.
  Name ->
  Q Exp
deriveDescribableExpWithOptions opts name = do
  mdoc <- getDoc (DeclDoc name)
  doc <- case mdoc of
    Nothing ->
      fail $
        "deriveDescribable: No Haddock documentation found for '"
          <> nameBase name
          <> "'.\n"
          <> "Make sure to:\n"
          <> "  1. Add a Haddock comment above the type declaration (-- | ...).\n"
          <> "  2. Compile with the -haddock GHC flag (e.g. add 'ghc-options: -haddock' to your .cabal file).\n"
          <> "  3. Separate the type declaration from this splice with $(pure []) if they are in the same module."
    Just d -> pure d
  constructorDocs <- getConstructorDocs opts name
  -- Build: \_ -> pack "<doc>"
  -- Haddock docs have a leading space, no trailing newline, and escape "/" as "\/"
  let unescapeHaddock [] = []
      unescapeHaddock ('\\' : '/' : rest) = '/' : unescapeHaddock rest
      unescapeHaddock (c : rest) = c : unescapeHaddock rest
      normalizeDoc = (++ "\n") . dropWhile (== ' ') . unescapeHaddock
      renderField indent (fn, fd) = indent <> "- " <> fn <> ": " <> normalizeDoc fd
      -- A sum lists every constructor (by name alone if undocumented),
      -- with its documented fields indented beneath it.
      renderConstructor (cn, mcd, fields) =
        "- "
          <> cn
          <> maybe "\n" ((": " <>) . normalizeDoc) mcd
          <> concatMap (renderField "  ") fields
      -- A single constructor is the type itself, so its own doc (if any) is a line of its own,
      -- and its fields are listed directly. With tagSingleConstructors it is listed by its tag, as in a sum.
      constructorLines = case constructorDocs of
        [(_, mcd, fields)]
          | not (tagSingleConstructors opts) ->
              maybe "" normalizeDoc mcd <> concatMap (renderField "") fields
        cons -> concatMap renderConstructor cons
      fullDoc = normalizeDoc doc <> constructorLines
      docLit = litE (stringL fullDoc)
  [|\_ -> pack $docLit|]

{- | Collect, for each constructor of a type, its label, its Haddock (if any), and
the (label, doc) pairs of its documented fields. The constructor is labelled by the
'constructorTagModifier' of the 'Options' applied to its name, and a record field by
the 'fieldLabelModifier' applied to its name. Where that differs from the Haskell name,
the label is followed by the Haskell name, marked. A positional field (read with
@'ArgDoc'@) is labelled by @field N@ with @N@ counting from 1. Undocumented fields are
left out.

A one-line trailing comment after a constructor and all its arguments documents the
constructor, not its last argument. GHC attaches argument docs only if the constructor
has a leading Haddock comment, or each argument stands on a line of its own with its
own trailing comment.
-}
getConstructorDocs :: Options -> Name -> Q [(String, Maybe String, [(String, String)])]
getConstructorDocs opts name = do
  (_, cons) <- reifyCons name
  mapM collect cons
  where
    collect con = do
      let cn = conName con
      cdoc <- getDoc (DeclDoc cn)
      recordPairs <- mapM (\fn -> (fieldLabel fn,) <$> getDoc (DeclDoc fn)) [n | (Just n, _) <- conFields con]
      positionalPairs <-
        mapM
          (\i -> ("field " <> show (i + 1),) <$> getDoc (ArgDoc cn i))
          [0 .. length [() | (Nothing, _) <- conFields con] - 1]
      pure (constructorLabel cn, cdoc, [(fn, d) | (fn, Just d) <- recordPairs <> positionalPairs])

    constructorLabel = marked "constructor" (constructorTagModifier opts)
    fieldLabel = marked "field" (fieldLabelModifier opts)

    -- The name as the model writes it, followed by the Haskell name where the two differ.
    marked :: String -> (String -> String) -> Name -> String
    marked kind modifier n
      | written == nameBase n = written
      | otherwise = written <> " (Haskell " <> kind <> " " <> nameBase n <> ")"
      where
        written = modifier (nameBase n)

    conName (NormalC n _) = n
    conName (RecC n _) = n
    conName (InfixC _ n _) = n
    conName (ForallC _ _ c) = conName c
    conName (GadtC (n : _) _ _) = n
    conName (GadtC [] _ _) = mkName ""
    conName (RecGadtC (n : _) _ _) = n
    conName (RecGadtC [] _ _) = mkName ""
