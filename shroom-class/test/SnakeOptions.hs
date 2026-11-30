{- | The aeson options of the types in "Main" that are encoded with their own options.
They live in a module of their own because a splice can only run functions of other modules.
-}
module SnakeOptions (snakeOptions, snakeTaggedOptions) where

-- aeson
import Data.Aeson (Options (..), camelTo2, defaultOptions)

-- | Keys and tags in snake case.
snakeOptions :: Options
snakeOptions =
  defaultOptions
    { fieldLabelModifier = camelTo2 '_'
    , constructorTagModifier = camelTo2 '_'
    }

-- | Like 'snakeOptions', and a type with a single constructor is tagged too.
snakeTaggedOptions :: Options
snakeTaggedOptions = snakeOptions {tagSingleConstructors = True}
