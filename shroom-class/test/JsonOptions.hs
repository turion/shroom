{- | The aeson options of the types in "JsonCheck". They live in a module of their own because
a splice can only run functions of other modules.
-}
module JsonOptions (
  snakeOptions,
  snakeTaggedOptions,
  snakeWith,
  snakeFieldsOnly,
  snakeTagsOnly,
  connectOptions,
  statisticOptions,
  statisticSingleTaggedOptions,
) where

-- aeson
import Data.Aeson (Options (..), SumEncoding (..), camelTo2, defaultOptions, defaultTaggedObject)

-- base
import Data.Char (isUpper, toLower)
import Data.List (stripPrefix)

-- template-haskell
import Language.Haskell.TH (Name, nameBase)

-- | Snake case keys and tags, with the given sum encoding.
snakeWith :: SumEncoding -> Options
snakeWith encoding =
  defaultOptions
    { fieldLabelModifier = camelTo2 '_'
    , constructorTagModifier = camelTo2 '_'
    , sumEncoding = encoding
    }

-- | Snake case keys and tags, with the default sum encoding.
snakeOptions :: Options
snakeOptions = snakeWith defaultTaggedObject

-- | Like 'snakeOptions', and a type with a single constructor is tagged too.
snakeTaggedOptions :: Options
snakeTaggedOptions = snakeOptions {tagSingleConstructors = True}

-- | Snake case keys, and tags as the constructor names.
snakeFieldsOnly :: Options
snakeFieldsOnly = snakeOptions {constructorTagModifier = id}

-- | Snake case tags, and keys as the field names.
snakeTagsOnly :: Options
snakeTagsOnly = snakeOptions {fieldLabelModifier = id}

{- | The settings of connect's @jsonOptions@: a field loses an underscore and the name of its
type, then starts in lower case. The first letter stands in for connect's @camel@, which is
the same for the single words of these fields.
-}
connectOptions :: Name -> Options
connectOptions n =
  defaultOptions
    { fieldLabelModifier = camelize . drop (length (nameBase n) + 1)
    , tagSingleConstructors = True
    , omitNothingFields = True
    , allNullaryToStringTag = True
    , unwrapUnaryRecords = True
    }
  where
    camelize s@('_' : _) = s
    camelize (c : cs) = toLower c : cs
    camelize [] = []

{- | The settings of connect's @statisticJsonOptions@: those of 'connectOptions', each
constructor the only key of an object, without the name of its type in front, and a type with
a single constructor without a tag.
-}
statisticOptions :: Name -> Options
statisticOptions n =
  base
    { sumEncoding = ObjectWithSingleField
    , constructorTagModifier = shortConstructorName (nameBase n)
    , tagSingleConstructors = False
    }
  where
    base = connectOptions n

-- | 'statisticOptions' for a type with exactly one nullary constructor, which is written as its tag.
statisticSingleTaggedOptions :: Name -> Options
statisticSingleTaggedOptions n = base {tagSingleConstructors = True}
  where
    base = statisticOptions n

-- | A constructor name without the name of its type, as far as a word of its own is left.
shortConstructorName :: String -> String -> String
shortConstructorName typeName constructor = case stripPrefix typeName constructor of
  Just short@(c : _) | isUpper c -> short
  _ -> constructor
