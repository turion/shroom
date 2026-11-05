{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Types
Description : Small example types for the offline tests.
-}
module Types where

-- base
import GHC.Generics (Generic)

-- text
import Data.Text (Text)
import Data.Text qualified as T

-- aeson
import Data.Aeson (FromJSON, ToJSON)

-- openapi3
import Data.OpenApi (ToSchema)

-- generics-sop
import Generics.SOP qualified as SOP

-- containers

-- universe-base
import Data.Universe.Class (Finite, Universe)

-- shroom

import Control.Monad.Prompt.Promptable (Promptable)
import Data.Shroom.Class
import Data.Shroom.Class.TH (deriveDescribable)

-- | A user with a name and an email address.
data User = User
  { userName :: Text
  -- ^ The user's full name.
  , userEmail :: Text
  -- ^ The user's email address.
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

-- | An integer counter that keeps track of how many times an event has occurred.
newtype Counter = Counter Int
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, SOP.Generic, SOP.HasDatatypeInfo)

-- | A geographic coordinate expressed as a latitude\/longitude pair.
data Coordinate = Coordinate
  { latitude :: Double
  -- ^ The latitude in degrees.
  , longitude :: Double
  -- ^ The longitude in degrees.
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)
  deriving anyclass (SOP.Generic, SOP.HasDatatypeInfo)

-- | A property of a user that should hold.
data UserProperty = UserEmailNotEmpty | UserEmailHasAtSign
  deriving (Bounded, Enum, Universe, Finite, Eq, Ord, Show)

$(deriveDescribable ''User)

instance Surveyable User where
  type Property User = UserProperty
  describeProperties _ UserEmailNotEmpty = Just "The email address is not empty."
  describeProperties _ UserEmailHasAtSign = Just "The email address must contain an '@' character."
  propertyHolds user UserEmailNotEmpty = not (T.null (userEmail user))
  propertyHolds user UserEmailHasAtSign = T.elem '@' (userEmail user)

instance Promptable User

$(deriveDescribable ''Counter)

instance Surveyable Counter where
  type Property Counter = Structural Counter
  examples _ = [Counter 0]

instance Promptable Counter

$(deriveDescribable ''Coordinate)

instance Surveyable Coordinate where
  type Property Coordinate = Structural Coordinate

instance Promptable Coordinate
