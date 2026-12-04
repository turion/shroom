{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

-- base
import Control.Exception (SomeException, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Char (isAlphaNum)
import Data.Foldable (asum)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.Exit (die)

-- text
import Data.Text (Text, pack)
import Data.Text qualified as T

-- effectful
import Effectful (runEff)

-- aeson
import Data.Aeson (FromJSON, ToJSON)
import Data.Aeson qualified as Aeson
import Data.Aeson.Decoding (toEitherValue)
import Data.Aeson.Decoding.Text (textToTokens)

-- openapi3
import Data.OpenApi (ToSchema)

-- generics-sop
import Generics.SOP qualified as SOP

-- baikai
import Baikai.Api (Api (AnthropicMessages))
import Baikai.Auth (ApiKeySource (ApiKeyLiteral))
import Baikai.Error qualified as BE
import Baikai.Message (AssistantPayload (content))
import Baikai.Model (mkModel)
import Baikai.Options (Options (apiKey, maxTokens), emptyOptions)
import Baikai.Response (Response (message), flattenAssistantText, responseError)

-- baikai-effectful
import Baikai.Effectful (complete, runBaikai)

-- baikai-claude
import Baikai.Provider.Claude.Api qualified as ClaudeProvider

-- tasty
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

-- shroom
import Control.Monad.Prompt (Promptable)
import Control.Monad.Prompt.Backend (Backend (..), BackendError (..), BackendReply (..))
import Control.Monad.Prompt.Baikai (claudeBackend, contextItemsToBaikai)
import Control.Monad.Prompt.Effect (PromptConfig (..), defaultPromptConfig)
import Control.Monad.Prompt.Effect qualified as Effect
import Control.Monad.Prompt.Promptable qualified as Promptable
import Control.Monad.Prompt.Tool (ToolHandler (..), Toolable (..), runTool)
import Control.Monad.Prompt.Tool.Web (
  DuckDuckGoSearch,
  WebFetch,
  WikipediaSearch,
  duckDuckGoSearchHandler,
  webFetchHandler,
  wikipediaSearchHandler,
 )

import Data.Shroom.Class (Describable (..), Surveyable (..))
import Data.Shroom.Class.TH (deriveJSONAndDescribable)

-- test
import GenericTypes (Name (..), NameProperty (..))
import Integration.Cases (backendIntegrationTests)
import WebToolReport (toolResults, webToolReportChain)

-- * Fake broken tool for testing failure reporting

newtype FakeBrokenSearch = FakeBrokenSearch {brokenQuery :: Text}
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, SOP.Generic, SOP.HasDatatypeInfo)

instance Describable FakeBrokenSearch where
  describeType _ = "A search query that always fails with a 404 error."

instance Surveyable FakeBrokenSearch

instance Promptable FakeBrokenSearch

instance Toolable FakeBrokenSearch where
  toolDescription _ = Just "Always returns an HTTP 404 error."

fakeBrokenSearchHandler :: ToolHandler FakeBrokenSearch
fakeBrokenSearchHandler = ToolHandler $ \_ -> pure (Left "HTTP 404: not found")

-- * A letter with renamed keys, answered by a model that is sent no schema

-- | A letter to a recipient.
data Letter = Letter
  { letterTo :: Name
  -- ^ Who receives the letter.
  , letterBody :: Text
  -- ^ The text of the letter.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToSchema, SOP.Generic, SOP.HasDatatypeInfo)

$(deriveJSONAndDescribable (Aeson.defaultOptions {Aeson.fieldLabelModifier = Aeson.camelTo2 '_'}) ''Letter)

-- The default 'Property' is 'Structural': the property of the recipient's 'Name', on the key @letter_to@.
instance Surveyable Letter

instance Promptable Letter

{- | A backend that calls Claude without a schema or a response format, as an application does
that cleans up the answer itself. Its first call is answered with the given reply and counted
in the 'IORef', and every later call goes to Claude. A call asks for a bare JSON object, and
its answer loses a Markdown code fence and everything but its last JSON value.
-}
cannedThenClaude :: (MonadIO m) => Text -> Text -> IORef Int -> IO (Backend m)
cannedThenClaude key canned calls = do
  ClaudeProvider.register
  let model = mkModel AnthropicMessages "claude-haiku-4-5-20251001" "https://api.anthropic.com"
      opts = emptyOptions {apiKey = Just (ApiKeyLiteral key), maxTokens = Just 4096}
  pure $ Backend $ \ctx typeDesc _schema _toolDefs -> liftIO $ do
    callNumber <- atomicModifyIORef' calls $ \n -> (n + 1, n)
    if callNumber == 0
      then pure $ Right $ BackendAnswer canned
      else do
        result <- try @SomeException $ runEff $ runBaikai $ complete model (contextItemsToBaikai ctx $ bareJsonRequest typeDesc) opts
        pure $ case result of
          Left ex -> Left $ BackendTransportError $ T.pack $ show ex
          Right response -> case responseError response of
            Just err -> Left $ BackendTransportError $ BE.message err
            Nothing -> Right $ BackendAnswer $ lastJsonValue $ stripCodeFence $ flattenAssistantText response.message.content

-- | The description of the reply type, with one more line that asks for a bare JSON object.
bareJsonRequest :: Text -> Text
bareJsonRequest typeDesc =
  typeDesc <> "\nAnswer with a single JSON object of this type only, with no explanation and no code block."

-- | The answer without a surrounding Markdown code fence, with or without a language tag.
stripCodeFence :: Text -> Text
stripCodeFence answer = case T.stripPrefix "```" stripped of
  Just afterFence -> T.strip $ withoutClosingFence $ T.strip $ T.dropWhile isAlphaNum afterFence
  Nothing -> stripped
  where
    stripped = T.strip answer
    withoutClosingFence body = fromMaybe body $ T.stripSuffix "```" body

{- | The answer up to the end of its last complete JSON value. An answer that does not start
with a complete JSON value is returned unchanged.
-}
lastJsonValue :: Text -> Text
lastJsonValue answer = maybe answer (uncurry lastOf) $ jsonValuePrefix answer
  where
    lastOf value rest = maybe value (uncurry lastOf) . asum $ jsonValuePrefix . snd <$> T.breakOnAll "{" rest

-- | The complete JSON value a text starts with, and what follows it.
jsonValuePrefix :: Text -> Maybe (Text, Text)
jsonValuePrefix text = case toEitherValue $ textToTokens text of
  Right (_, rest) -> Just (T.stripEnd $ T.dropEnd (T.length rest) text, rest)
  Left _ -> Nothing

main :: IO ()
main = do
  mKey <- lookupEnv "ANTHROPIC_API_KEY"
  case mKey of
    Nothing -> die "ANTHROPIC_API_KEY not set; the Claude integration suite needs it to run"
    Just key -> integrationTests (pack key) >>= defaultMain

integrationTests :: Text -> IO TestTree
integrationTests key = do
  backend <- claudeBackend key
  pure $
    testGroup
      "Claude API integration"
      [ backendIntegrationTests backend
      , testCase "a broken property on a renamed field is repaired without a schema" $ do
          calls <- newIORef (0 :: Int)
          schemaFree <- cannedThenClaude key "{\"letter_to\": \"\", \"letter_body\": \"Thank you for the dinner.\"}" calls
          let pcfg = defaultPromptConfig {maxRetries = 3, debugLog = Just (putStrLn . T.unpack)}
          result <- Effect.runPromptResultEff schemaFree pcfg $ do
            Effect.context "Write a short letter that thanks Ada Lovelace for dinner."
            Promptable.prompt @Letter
          claudeCalls <- subtract 1 <$> readIORef calls
          case result of
            Left err -> assertFailure $ T.unpack err
            Right letter -> do
              assertBool "the recipient satisfies the property" $ propertyHolds (letterTo letter) NameNotEmpty
              assertBool "Claude was called after the canned reply" $ claudeCalls >= 1
      , testCase "web tools smoke test: all three tools work" $ do
          let pcfg = defaultPromptConfig {maxRetries = 3, maxToolSteps = Just 15, debugLog = Just (putStrLn . T.unpack)}
          result <-
            Effect.runPromptResultEff backend pcfg $
              runTool duckDuckGoSearchHandler $
                runTool wikipediaSearchHandler $
                  runTool webFetchHandler $
                    webToolReportChain @'[DuckDuckGoSearch, WikipediaSearch, WebFetch]
          case result of
            Left err -> assertFailure (T.unpack err)
            Right report ->
              -- "ok" means success; anything else is a reported failure
              mapM_
                ( \(tool, status) ->
                    if status == "ok"
                      then pure ()
                      else assertFailure ("Tool " <> T.unpack tool <> " failed: " <> T.unpack status)
                )
                (toolResults report)
      , testCase "web tools: broken tool failure is reported" $ do
          let pcfg = defaultPromptConfig {maxRetries = 3, maxToolSteps = Just 5, debugLog = Just (putStrLn . T.unpack)}
          result <-
            Effect.runPromptResultEff backend pcfg $
              runTool fakeBrokenSearchHandler (webToolReportChain @'[FakeBrokenSearch])
          case result of
            Left err -> assertFailure (T.unpack err)
            Right report ->
              case lookup "fake_broken_search" (toolResults report) of
                Nothing -> assertFailure "fake_broken_search missing from report"
                Just "ok" -> assertFailure "Expected fake_broken_search to be reported as failed, but got ok"
                Just _ -> pure () -- model correctly reported a non-ok status
      ]
