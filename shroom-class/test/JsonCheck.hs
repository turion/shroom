{-# LANGUAGE TemplateHaskell #-}

{- | Checks that the description of a type lists the keys and tags its JSON encoding writes.
Each type is derived with 'deriveJSONAndDescribable' under one set of aeson options, and the
encoding of an example of every constructor is compared with 'describeType'.
-}
module JsonCheck where

-- aeson
import Data.Aeson (SumEncoding (..), Value (..), defaultOptions, defaultTaggedObject, toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.TH (deriveJSON)

-- base
import Data.List (nub, sort)
import Data.Proxy (Proxy (..))

-- text
import Data.Text (Text)
import Data.Text qualified as T

-- tasty
import Test.Tasty (TestTree, testGroup)

-- tasty-hunit
import Test.Tasty.HUnit (testCase, (@?=))

-- shroom-class
import Data.Shroom.Class (Describable, describeType)
import Data.Shroom.Class.TH (deriveDescribableWithOptions, deriveJSONAndDescribable)
import JsonOptions

-- * Default options

-- | A dispatch of goods, encoded with the default options.
data DispatchPlain
  = -- | Goods sent to a recipient.
    SendPlain
      { recipientPlain :: Text
      -- ^ Who receives the goods.
      , notePlain :: Maybe Text
      -- ^ A note for the carrier.
      }
  | -- | Goods collected from a depot.
    CollectPlain
      -- | The name of the depot.
      Text
  | -- | Nothing is moved.
    IdlePlain

$(deriveJSONAndDescribable defaultOptions ''DispatchPlain)

-- * Snake case under each sum encoding

-- | A dispatch of goods, encoded with snake case names and a tag field.
data DispatchObject
  = -- | Goods sent to a recipient.
    SendObject
      { recipientObject :: Text
      -- ^ Who receives the goods.
      , noteObject :: Maybe Text
      -- ^ A note for the carrier.
      }
  | -- | Goods collected from a depot.
    CollectObject
      -- | The name of the depot.
      Text
  | -- | Nothing is moved.
    IdleObject

$(deriveJSONAndDescribable (snakeWith defaultTaggedObject) ''DispatchObject)

-- | A dispatch of goods, encoded with snake case names and no tag.
data DispatchUntagged
  = -- | Goods sent to a recipient.
    SendUntagged
      { recipientUntagged :: Text
      -- ^ Who receives the goods.
      , noteUntagged :: Maybe Text
      -- ^ A note for the carrier.
      }
  | -- | Goods collected from a depot.
    CollectUntagged
      -- | The name of the depot.
      Text
  | -- | Nothing is moved.
    IdleUntagged

$(deriveJSONAndDescribable (snakeWith UntaggedValue) ''DispatchUntagged)

-- | A dispatch of goods, encoded with snake case names and the tag as the only key.
data DispatchSingle
  = -- | Goods sent to a recipient.
    SendSingle
      { recipientSingle :: Text
      -- ^ Who receives the goods.
      , noteSingle :: Maybe Text
      -- ^ A note for the carrier.
      }
  | -- | Goods collected from a depot.
    CollectSingle
      -- | The name of the depot.
      Text
  | -- | Nothing is moved.
    IdleSingle

$(deriveJSONAndDescribable (snakeWith ObjectWithSingleField) ''DispatchSingle)

-- | A dispatch of goods, encoded with snake case names and the tag in an array.
data DispatchPair
  = -- | Goods sent to a recipient.
    SendPair
      { recipientPair :: Text
      -- ^ Who receives the goods.
      , notePair :: Maybe Text
      -- ^ A note for the carrier.
      }
  | -- | Goods collected from a depot.
    CollectPair
      -- | The name of the depot.
      Text
  | -- | Nothing is moved.
    IdlePair

$(deriveJSONAndDescribable (snakeWith TwoElemArray) ''DispatchPair)

-- * The options of connect's @jsonOptions@

-- | A weighing, encoded with connect's options.
data Weighing
  = -- | A reading of a scale.
    ScaleReading
      { _weighingScale :: Text
      -- ^ The scale that gave the reading.
      , _weighingNote :: Maybe Text
      -- ^ A note by the weigher.
      }
  | -- | A weight written in by hand.
    ManualEntry
      -- | The weight in grams.
      Int
  | -- | Nothing was weighed.
    NoWeight

$(deriveJSONAndDescribable (connectOptions ''Weighing) ''Weighing)

-- | A stamp, a record with a single constructor, which connect's options tag.
data Stamp
  = -- | The stamp of a post office.
    Stamp
    { _stampTown :: Text
    -- ^ The town of the post office.
    , _stampYear :: Maybe Int
    -- ^ The year of stamping.
    }

$(deriveJSONAndDescribable (connectOptions ''Stamp) ''Stamp)

-- | The finish of a stamp, a type whose constructors are all nullary.
data Finish
  = -- | Without shine.
    Matte
  | -- | With shine.
    Glossy

$(deriveJSONAndDescribable (connectOptions ''Finish) ''Finish)

-- * The options of connect's @statisticJsonOptions@

-- | The size of a parcel, encoded with the options of connect's statistic language.
data ParcelSize
  = -- | A parcel that fits a letter box.
    ParcelSizeSmall
      -- | The weight limit in grams.
      Int
  | -- | A parcel that comes in a crate.
    ParcelSizeLarge
      { _parcelSizeCrate :: Text
      -- ^ The kind of crate.
      , _parcelSizeNote :: Maybe Text
      -- ^ A note for the carrier.
      }
  | -- | A parcel of no size.
    ParcelSizeNone

$(deriveJSONAndDescribable (statisticOptions ''ParcelSize) ''ParcelSize)

-- | A manifest, a record with a single constructor, which the statistic options leave untagged.
data Manifest
  = -- | The list of a lorry's load.
    Manifest
    { _manifestCarrier :: Text
    -- ^ The carrier of the load.
    , _manifestRef :: Maybe Text
    -- ^ The reference of the load.
    }

$(deriveJSONAndDescribable (statisticOptions ''Manifest) ''Manifest)

-- | A marker with exactly one nullary constructor, which is written as its tag.
data Marker
  = -- | The only marker there is.
    MarkerOnly

$(deriveJSONAndDescribable (statisticSingleTaggedOptions ''Marker) ''Marker)

-- | A seal, a record with a single field, which the statistic options write as the bare value.
newtype Seal
  = -- | The seal of a customs office.
    Seal
    { _sealColour :: Text
    -- ^ The colour of the wax.
    }

$(deriveJSONAndDescribable (statisticOptions ''Seal) ''Seal)

-- * Descriptions that skip a modifier

-- | A booking, encoded with snake case keys but described by its field names.
data BookingFields = BookingFields
  { guestNameFields :: Text
  -- ^ The name of the guest.
  , roomNumberFields :: Int
  -- ^ The number of the room.
  }

$(deriveJSON (snakeWith defaultTaggedObject) ''BookingFields)
$(deriveDescribableWithOptions snakeTagsOnly ''BookingFields)

-- | A booking, encoded with snake case tags but described by its constructor names.
data BookingTags
  = -- | A room is reserved.
    ReserveTags
      -- | The name of the guest.
      Text
  | -- | The reservation is cancelled.
    CancelTags

$(deriveJSON (snakeWith defaultTaggedObject) ''BookingTags)
$(deriveDescribableWithOptions snakeFieldsOnly ''BookingTags)

-- * The check

-- | The encoding of a type and its description, with the names the encoding is expected to write.
data Encoded = Encoded
  { label :: String
  , described :: Text
  -- ^ The 'describeType' of the type.
  , reserved :: [Text]
  -- ^ The keys the sum encoding writes of its own accord.
  , encodings :: [Value]
  -- ^ The encoding of an example of every constructor.
  , written :: [Text]
  -- ^ The keys and tags the encodings write, which no option leaves out.
  }

-- | A payload every example carries in its fields, which is no key and no tag.
payload :: Text
payload = "payload"

{- | The keys and tags of an encoding. These are the keys of every object and every string,
other than the payload and the keys of the sum encoding itself.
-}
writtenNames :: [Text] -> Value -> [Text]
writtenNames own = filter (`notElem` payload : own) . go
  where
    go (Object o) = concat [Key.toText k : go x | (k, x) <- KeyMap.toList o]
    go (Array xs) = concatMap go xs
    go (String s) = [s]
    go _ = []

-- | The names a description lists: each line that opens a constructor or a field.
listedNames :: Text -> [Text]
listedNames description =
  [ T.takeWhile (\c -> c /= ':' && c /= ' ') name
  | line <- T.lines description
  , Just name <- [T.stripPrefix "- " $ T.stripStart line]
  ]

-- | The names the examples of an encoding write.
writtenBy :: Encoded -> [Text]
writtenBy e = nub $ concatMap (writtenNames $ reserved e) $ encodings e

-- | The names an encoding writes that its description does not list.
missingNames :: Encoded -> [Text]
missingNames e = filter (`notElem` listedNames (described e)) $ writtenBy e

checkEncoded :: Encoded -> TestTree
checkEncoded e =
  testGroup
    (label e)
    [ testCase "the examples write the names the case expects" $
        sort (writtenBy e) @?= sort (written e)
    , testCase "the description lists every name the examples write" $
        missingNames e @?= []
    ]

-- | The description of a type, with the encodings of examples of its constructors.
encoded :: (Describable a) => String -> [Text] -> [Value] -> [Text] -> Proxy a -> Encoded
encoded name reservedKeys examples names p = Encoded name (describeType p) reservedKeys examples names

-- | The keys the tagged object encoding writes of its own accord.
taggedKeys :: [Text]
taggedKeys = ["tag", "contents"]

jsonChecks :: TestTree
jsonChecks =
  testGroup
    "descriptions follow the encoding of deriveJSONAndDescribable"
    [ checkEncoded $
        encoded
          "defaultOptions"
          taggedKeys
          [ toJSON $ SendPlain payload $ Just payload
          , toJSON $ CollectPlain payload
          , toJSON IdlePlain
          ]
          ["SendPlain", "recipientPlain", "notePlain", "CollectPlain", "IdlePlain"]
          (Proxy @DispatchPlain)
    , checkEncoded $
        encoded
          "snake case, tag field and contents field"
          taggedKeys
          [ toJSON $ SendObject payload $ Just payload
          , toJSON $ CollectObject payload
          , toJSON IdleObject
          ]
          ["send_object", "recipient_object", "note_object", "collect_object", "idle_object"]
          (Proxy @DispatchObject)
    , checkEncoded $
        encoded
          "snake case, untagged: only a nullary constructor is written as its tag"
          []
          [ toJSON $ SendUntagged payload $ Just payload
          , toJSON $ CollectUntagged payload
          , toJSON IdleUntagged
          ]
          ["recipient_untagged", "note_untagged", "idle_untagged"]
          (Proxy @DispatchUntagged)
    , checkEncoded $
        encoded
          "snake case, the tag as the only key"
          []
          [ toJSON $ SendSingle payload $ Just payload
          , toJSON $ CollectSingle payload
          , toJSON IdleSingle
          ]
          ["send_single", "recipient_single", "note_single", "collect_single", "idle_single"]
          (Proxy @DispatchSingle)
    , checkEncoded $
        encoded
          "snake case, the tag in a two-element array"
          []
          [ toJSON $ SendPair payload $ Just payload
          , toJSON $ CollectPair payload
          , toJSON IdlePair
          ]
          ["send_pair", "recipient_pair", "note_pair", "collect_pair", "idle_pair"]
          (Proxy @DispatchPair)
    , checkEncoded $
        encoded
          "connect's jsonOptions, a sum"
          taggedKeys
          [ toJSON $ ScaleReading payload $ Just payload
          , toJSON $ ManualEntry 7
          , toJSON NoWeight
          ]
          ["ScaleReading", "scale", "note", "ManualEntry", "NoWeight"]
          (Proxy @Weighing)
    , checkEncoded $
        encoded
          "connect's jsonOptions, a single-constructor record is tagged"
          taggedKeys
          [toJSON $ Stamp payload $ Just 2026]
          ["Stamp", "town", "year"]
          (Proxy @Stamp)
    , checkEncoded $
        encoded
          "connect's jsonOptions, constructors that are all nullary are strings"
          taggedKeys
          [toJSON Matte, toJSON Glossy]
          ["Matte", "Glossy"]
          (Proxy @Finish)
    , checkEncoded $
        encoded
          "statistic options, a sum with the constructor as the only key"
          []
          [ toJSON $ ParcelSizeSmall 7
          , toJSON $ ParcelSizeLarge payload $ Just payload
          , toJSON ParcelSizeNone
          ]
          ["Small", "Large", "crate", "note", "None"]
          (Proxy @ParcelSize)
    , checkEncoded $
        encoded
          "statistic options, a single-constructor record without a tag"
          []
          [toJSON $ Manifest payload $ Just payload]
          ["carrier", "ref"]
          (Proxy @Manifest)
    , checkEncoded $
        encoded
          "statistic options, a single nullary constructor with the tag turned on"
          []
          [toJSON MarkerOnly]
          ["Only"]
          (Proxy @Marker)
    , checkEncoded $
        encoded
          "statistic options, a unary record is its bare field: no key is left to compare"
          []
          [toJSON $ Seal payload]
          []
          (Proxy @Seal)
    , testGroup
        "a description that skips a modifier fails the check"
        [ testCase "skipping the field label modifier leaves the snake case keys unlisted" $
            sortedMissing
              ( encoded
                  "fields"
                  []
                  [toJSON $ BookingFields payload 12]
                  []
                  (Proxy @BookingFields)
              )
              @?= ["guest_name_fields", "room_number_fields"]
        , testCase "skipping the constructor tag modifier leaves the snake case tags unlisted" $
            sortedMissing
              ( encoded
                  "tags"
                  taggedKeys
                  [toJSON $ ReserveTags payload, toJSON CancelTags]
                  []
                  (Proxy @BookingTags)
              )
              @?= ["cancel_tags", "reserve_tags"]
        ]
    ]

-- | 'missingNames' in alphabetical order.
sortedMissing :: Encoded -> [Text]
sortedMissing = sort . missingNames
