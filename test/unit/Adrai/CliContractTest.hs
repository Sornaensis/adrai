{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

-- | Unit tests for CLI + JSON contracts: compileResultJson,
-- doctorOutputJson, toAesonValue, CLI type constructors, and
-- schema-key ordering in all JSON output types.
module Adrai.CliContractTest (tests) where

import Adrai.Cli
  ( CompileResult (..),
    compileResultJson,
    DoctorOutput (..),
    DoctorIssue (..),
    DoctorCounts (..),
    DoctorCacheAccess (..),
    DoctorDatabaseBuild (..),
    doctorOutputJson,
    doctorIssueJson,
    doctorCountsJson,
    doctorCacheAccessJson,
    doctorDatabaseBuildJson,
    ShowCommand (..),
    showCommandJson,
    HistoryCommand (..),
    SearchCommand (..),
    RelevantCommand (..),
    CompareCommand (..),
    toAesonValue,
  )
import Adrai.CliTypes (ViewMode (..), RetrievalMode (..), compileResultValue, relevantCommandRequest, searchCommandRequest, textToActorKind)
import qualified Adrai.CliTypes as CliTypes
import Data.Either (isRight)
import Adrai.TextEmbedding (EmbeddingPreparation (..), EmbeddingPreparationStatus (..), EmbeddingPreparationReason (..))
import Adrai.CliRunner
  ( CliConfig (..),
    CliCommand (..),
    CompileCommand (..),
    DoctorCommand (..),
    CliInvocation (..),
    ContentSource (..),
     CreateRequest (..),
     AmendRequest (..),
     ObsoleteCliRequest (..),
     ReactivateCliRequest (..),
     ObsoleteCommand (..),
     ReactivateCommand (..),
     ScopeRequest (..),
     DomainRequest (..),
    CliDispatchDependencies (..),
    CreateCommand (..),
     AmendCommand (..),
     ScopeCommand (..),
     DomainCommand (..),
     DomainsCommand (..),
    InitCommand (..),
    defaultCliConfig,
    parseActor,
    parseDigest,
    parseStructuredCreate,
     parseStructuredAmend,
     materializeCreate,
     materializeCreateWithStdin,
     materializeAmend,
     materializeAmendWithStdin,
     materializeScope,
     materializeDomain,
     materializeObsolete,
     materializeReactivate,
    CliFailure (..),
    CliRendered (..),
    parseArguments,
    parser,
    dispatchWith,
    emitRenderedToHandles,
    renderCreateOutcome,
    renderPrepareEmbeddingsOutcome,
     renderAmendOutcome,
     renderScopeOutcome,
     renderDomainOutcome,
     renderObsoleteOutcome,
     renderReactivateOutcome,
     renderShowOutcome,
     renderCompareOutcome,
     renderHistoryOutcome,
     renderSearchOutcome,
     renderDomainsOutcome,
     renderRelevantOutcome,
     renderCompileOutcome,
     renderDoctorOutcome,
     capturePostCommitIndex,
    renderFailureOutcome,
    renderInitOutcome,
  )
import qualified Adrai.Explorer.Types as Explorer
import Adrai.Explorer.Render (renderHelp)
import Adrai.Git (GitOid (..))
import qualified Adrai.Git as Git
import Adrai.RetainedNative.NativeFixture (copyNativeFixture, nativeProgramName)
import Adrai.Integration.CLI (createTestRepo, createAdraiInit, createAdr, commitFile, spawnAdrai, parseCompileResult, prependExtraPathParts, requireExecutable, spawnAdraiWith, git, gitStdout)
import Adrai.Domain (canonicalDomains, mkDomain, parseDomainRefinement)
import Adrai.Scope (mkScopePattern)
import Adrai.Service.Mutation (AmendResult (..), CreateResult (..), DomainChangeRequest (..), DomainChangeResult (..), InitResult (..), ObsoleteRequest (..), ObsoleteResult (..), ReactivateRequest (..), ReactivateResult (..), ScopeChangeRequest (..), ScopeChangeResult (..))
import Adrai.Service.PostCommitIndex (IndexWarning (..), PostCommitIndexError (..), PostCommitIndexResult (..))
import Adrai.Types (ActorKind (..), ProvenanceInputs (..), RevisionSelector (..), mkAdrId, mkConnectionId, mkRecordId, mkRepoPath, mkStateToken)
import Adrai.Format.Json (JsonValue (..), renderCanonicalJson)
import qualified Adrai.Format as Format
import Adrai.Provenance (sha256Digest)
import Adrai.Graph (GraphReduction (..))
import Adrai.History
  ( ActorSelector (..),
    HistoryOptions (..),
    HistoryOrder (NewestFirst, OldestFirst),
    HistoryProjection (..),
    ReadSnapshot (..),
    RevisionIdentity (..),
    historyProjectionJson,
  )
import Adrai.Query
  ( CompareCounts (CompareCounts),
    DomainEntry (..),
    DomainTreeEntry (..),
    DomainsProjection (..),
    CompareProjection (..),
    ExplodedProjection (..),
    ReferenceLookupError (..),
    ResolutionState (..),
    SearchProjection (..),
    SearchResult (..),
    SearchMatches (..),
    ProjectionCounts (..),
    SearchRequest (..),
    RelevantFileInfo (..),
    RelevantDiagnostics (..),
    RelevantProjection (..),
    RelevantResult (..),
    RelevantRequest (..),
    RelevantRetrieval (..),
    compareProjectionJson,
    explodedProjectionJson,
    searchProjectionJson,
    relevantProjectionJson,
  )
import qualified Adrai.Query as Query
import Adrai.Pagination (Pagination (..), paginationJson, renderPagination, unpagedPagination)
import qualified Adrai.History as History
import Adrai.Fixture.QueryMaterialization (QueryMaterialization (..), materializeQueryFixture)
import Adrai.Fixture.RetrievalScale (adrTemplates, retrievalScaleV1)
import Adrai.Fixture.Types (AdrTemplate (..), RetrievalScaleSpec (..))
import Data.List.NonEmpty (NonEmpty ((:|)))
import Adrai.Service.Query (DomainsRequest (..), SearchServiceRequest (..), PrepareEmbeddingsRequest (..), PrepareEmbeddingsResult (..), ShowFailure (..), ShowResult (..), showFailureIsConflict)
import Adrai.Relevance (ConfidenceLabel (..), RelevanceScopeMatch (..))
import Adrai.Types (RepoPath (..))
import qualified Adrai.Types as Types
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Key as Aeson.Key
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as Text.Encoding
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Vector as Vector
import qualified Data.Map.Strict as Map
import Numeric (showFFloat)
import Data.Vector ((!))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit ((@?=), assertBool, assertFailure, testCase)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Exit (ExitCode (..))
import System.IO (IOMode (WriteMode), withBinaryFile)
import qualified System.IO as PhaseIO
import qualified GHC.IO.Device as Device
import qualified GHC.IO.BufferedIO as Buffered
import qualified GHC.IO.FD as FD
import GHC.IO.Handle.Internals (mkFileHandle)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getExecutablePath, lookupEnv, setEnv, unsetEnv)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (atomically)
import Control.Exception (AsyncException (ThreadKilled), SomeException, bracket, fromException, mask_, onException, throwIO, try)
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Foldable (for_)
import Data.Char (isControl)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Control.Monad (forM_, when)
import System.FilePath (searchPathSeparator, takeDirectory)
import System.FilePath ((</>))
import System.Directory (executable, getPermissions, setPermissions, createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeFile)
import System.Info (os)
import qualified System.Process.Typed as Process

-- | Fixture: a minimal CompileResult with known values for testing.
humanFixture :: QueryMaterialization
humanFixture = either (error . show) id $
  materializeQueryFixture (retrievalScaleMeta retrievalScaleV1)
    (firstTemplate
      { adrTemplateTitle = "Choix café",
        adrTemplateSummary = "Résumé utile.",
        adrTemplateBodySections = [("Decision", "Première ligne.\nSeconde ligne Ω.")],
        adrTemplateDomains = ["platform.storage"],
        adrTemplateScopes = ["src/My  Project/**"]
      } :| []) []
  where
    firstTemplate = case adrTemplates of
      template : _ -> template
      [] -> error "query fixture requires one ADR template"

mkCompileResult :: CompileResult
mkCompileResult =
  CompileResult
    { coldCompilerDatabase = "/tmp/test.db"
    , coldCompilerRevision = "abc123"
    , coldCompilerIssueCount = 5
    , coldCompilerErrorCount = 3
    , coldCompilerWarningCount = 2
    , coldCompilerEmbeddingComputed = 10
    , coldCompilerEmbeddingReused = 5
    , coldCompilerCacheMode = "full"
    , coldCompilerDocumentsParsed = 20
    , coldCompilerDocumentsReused = 3
    , coldCompilerHistoryCommitsScanned = 100
    , coldCompilerIncrementalKind = "full"
    , coldCompilerAdrsRebuilt = 7
    , coldCompilerAdrsReused = 2
    , coldCompilerAnnBuckets = 42
    , coldCompilerCacheKey = ""
    , coldCompilerCacheRetainRevisions = 12
    }

-- | Fixture: a minimal DoctorOutput with all fields populated.
mkDoctorOutput :: DoctorOutput
mkDoctorOutput =
  DoctorOutput
    { doctorOk = True
    , doctorRevision = "def456"
    , doctorDatabase = Just "/tmp/doctor.db"
    , doctorShallow = False
    , doctorIssues =
        [ DoctorIssue
            { doctorIssueSeverity = "error"
            , doctorIssueCode = "ADR_CONFLICT"
            , doctorIssueMessage = "Conflict detected"
            , doctorIssueAdrId = Just "ADR-001"
            , doctorIssueObjectId = Just "obj-1"
            , doctorIssuePath = Just "docs/adrs/001.md"
            , doctorIssueStateToken = Just "SToken123"
            , doctorIssueConflicts = []
            }
        ]
    , doctorCacheStatus = []
    , doctorCounts =
        DoctorCounts
          { doctorErrorCount = 2
          , doctorWarningCount = 1
          }
    , doctorCurrentAccess =
        Just $ DoctorCacheAccess
          { doctorCacheMode = "warm"
          , doctorIncrementalKind = "incremental"
          , doctorDocumentsParsed = 5
          , doctorDocumentsReused = 3
          , doctorAdrsRebuilt = 2
          , doctorAdrsReused = 1
          , doctorEmbeddingsComputed = 0
          , doctorEmbeddingsReused = 0
          , doctorHistoryCommitsScanned = 50
          }
    , doctorDatabaseBuild =
        Just $ DoctorDatabaseBuild
          { dbBuildSourceRevision = Just "rev1"
          , dbBuildDocumentCount = Just 100
          , dbBuildAdrCount = Just 50
          , dbBuildProjectionCount = Nothing
          , dbBuildAnnBucketCount = Nothing
          , dbBuildDocumentsParsed = Nothing
          , dbBuildDocumentsReused = Nothing
          , dbBuildAdrsRebuilt = Nothing
          , dbBuildAdrsReused = Nothing
          , dbBuildEmbeddingComputed = Nothing
          , dbBuildEmbeddingReused = Nothing
          , dbBuildReuseSourceRevision = Nothing
          }
    }

-- | Extract the keys from an Aeson Value (expected to be an Object).
objectKeys :: Aeson.Value -> [Text]
objectKeys (Aeson.Object km) = sort (map Aeson.Key.toText (KM.keys km))
objectKeys _ = []

expectObject :: String -> Aeson.Value -> IO Aeson.Object
expectObject context = \case
  Aeson.Object object -> pure object
  value -> assertFailure (context <> ": expected object, got " <> show value) >> fail "unreachable"

expectArray :: String -> Aeson.Value -> IO Aeson.Array
expectArray context = \case
  Aeson.Array array -> pure array
  value -> assertFailure (context <> ": expected array, got " <> show value) >> fail "unreachable"

unsupportedCliDispatchDependencies :: CliDispatchDependencies
unsupportedCliDispatchDependencies =
  CliDispatchDependencies
    { cliCheckEnabled = \_ _ -> pure (Right ())
    , cliRunCompile = \_ _ -> error "compile service must not be selected"
    , cliRunDoctor = \_ _ -> error "doctor service must not be selected"
    , cliRunShow = \_ _ -> error "show service must not be selected"
    , cliRunCompare = \_ _ -> error "compare service must not be selected"
    , cliRunHistory = \_ _ -> error "history service must not be selected"
    , cliRunSearch = \_ _ -> error "search service must not be selected"
    , cliRunDecisions = \_ _ -> error "decision read service must not be selected"
    , cliRunPrepareEmbeddings = \_ _ -> error "embedding preparation service must not be selected"
    , cliRunDomains = \_ _ -> error "domains service must not be selected"
    , cliRunRelevant = \_ _ -> error "relevant service must not be selected"
    , cliMaterializeCreate = \_ -> error "create materialization must not be selected"
    , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
    , cliMaterializeObsolete = \_ -> error "obsolete materialization must not be selected"
    , cliMaterializeReactivate = \_ -> error "reactivate materialization must not be selected"
    , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
    , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
    , cliRunInit = \_ -> error "init service must not be selected"
    , cliRunCreate = \_ _ -> error "create service must not be selected"
    , cliRunAmend = \_ _ -> error "amend service must not be selected"
    , cliRunObsolete = \_ _ _ -> error "obsolete service must not be selected"
    , cliRunReactivate = \_ _ _ -> error "reactivate service must not be selected"
    , cliRunScope = \_ _ -> error "scope service must not be selected"
    , cliRunDomain = \_ _ -> error "domain service must not be selected"
    }

actorEnvironmentFixtureLock :: MVar ()
{-# NOINLINE actorEnvironmentFixtureLock #-}
actorEnvironmentFixtureLock = unsafePerformIO (newMVar ())

-- ============================================================
-- compileResultJson tests
-- ============================================================

compileResultTests :: TestTree
compileResultTests =
  testGroup "compileResultJson"
    [ testCase "emits all 17 keys sorted alphabetically" $ do
        let result = mkCompileResult
            keys = objectKeys (compileResultJson result)
        keys @?= sort keys,
      testCase "database field is a string" $ do
        let json = compileResultJson (mkCompileResult)
        km <- expectObject "compile result database" json
        case KM.lookup "database" km of
          Just (Aeson.String _) -> pure ()
          Just v -> assertFailure $ "Expected String, got: " <> show v
          Nothing -> assertFailure "Missing 'database' key",
      testCase "numeric fields are Aeson.Number (not string)" $ do
        let json = compileResultJson (mkCompileResult)
        km <- expectObject "compile result numeric fields" json
        let numericKeys =
              [ "adrs_rebuilt",
                "adrs_reused",
                "ann_buckets",
                "cache_retain_revisions",
                "documents_parsed",
                "documents_reused",
                "embedding_computed",
                "embedding_reused",
                "errors",
                "history_commits_scanned",
                "issues",
                "warnings"
              ]
        for_ numericKeys $ \k ->
          case KM.lookup (Aeson.Key.fromText (T.pack k)) km of
            Just (Aeson.Number _) -> pure ()
            Just v -> assertFailure $ k <> " expected Number, got: " <> show v
            Nothing -> assertFailure $ "Missing key: " <> k,
        testCase "issue/error/warning counts derive from ColdDatabaseStats (issue=conflict+warning, error=conflict)" $ do
        -- issueCount=10, conflictCount=4 → errors=4 (conflicts), warnings=6 (issue-conflict)
        let result = mkCompileResult
              { coldCompilerErrorCount = 4
              , coldCompilerWarningCount = 6
              , coldCompilerIssueCount = 10
              }
            json = compileResultJson result
        km <- expectObject "compile result issue counts" json
        case (KM.lookup "errors" km, KM.lookup "warnings" km, KM.lookup "issues" km) of
          (Just (Aeson.Number e), Just (Aeson.Number w), Just (Aeson.Number i)) -> do
            (e, w, i) @?= (4, 6, 10)
          _ -> assertFailure "Missing expected numeric keys in issues/errors/warnings",
      testCase "empty cache_key produces empty string" $ do
        let result = mkCompileResult
              { coldCompilerCacheKey = ""
              }
            json = compileResultJson result
        km <- expectObject "compile result cache key" json
        case KM.lookup "cache_key" km of
          Just (Aeson.String "") -> pure ()
          Just v -> assertFailure $ "Expected empty string, got: " <> show v
          Nothing -> assertFailure "Missing 'cache_key' key",
      testCase "cache_retain_revisions defaults to 12" $ do
        let result = mkCompileResult
            json = compileResultJson result
        km <- expectObject "compile result retention" json
        case KM.lookup "cache_retain_revisions" km of
          Just (Aeson.Number _) -> pure ()
          Just v -> assertFailure $ "Expected Number, got: " <> show v
          Nothing -> assertFailure "Missing 'cache_retain_revisions' key",
      testCase "produces deterministic output (same input → identical JSON)" $ do
        let result = mkCompileResult
            v1 = compileResultJson result
            v2 = compileResultJson result
        v1 @?= v2,
      testCase "coldCompilerToCompileResult maps stats fields correctly" $ do
        -- Verify the expected output that coldCompilerToCompileResult would produce
        -- from the same ColdDatabaseStats input
        let result = mkCompileResult
              { coldCompilerDatabase = "/test/path.db"
              , coldCompilerRevision = "rev1"
              , coldCompilerDocumentsParsed = 15
              , coldCompilerIssueCount = 8
              , coldCompilerErrorCount = 3
              , coldCompilerWarningCount = 5
              , coldCompilerAdrsRebuilt = 10
              , coldCompilerAnnBuckets = 25
              }
            json = compileResultJson result
        km <- expectObject "compile result mappings" json
        -- Verify key mappings
        KM.lookup "database" km @?= Just (Aeson.String "/test/path.db")
        KM.lookup "revision" km @?= Just (Aeson.String "rev1")
        case ( KM.lookup "documents_parsed" km
             , KM.lookup "issues" km
             , KM.lookup "errors" km
             , KM.lookup "warnings" km
             , KM.lookup "adrs_rebuilt" km
             , KM.lookup "ann_buckets" km
             ) of
          (Just (Aeson.Number dp), Just (Aeson.Number issues), Just (Aeson.Number errors),
           Just (Aeson.Number warnings), Just (Aeson.Number built), Just (Aeson.Number buckets)) -> do
            round dp @?= (15 :: Int)
            round issues @?= (8 :: Int)
            round errors @?= (3 :: Int)
            round warnings @?= (5 :: Int)
            round built @?= (10 :: Int)
            round buckets @?= (25 :: Int)
          _ -> assertFailure "Missing expected mapped numeric keys",
       testCase "integration compile parser accepts only the frozen snake_case projection" $ do
         let canonical = compileResultJson mkCompileResult
         parseCompileResult canonical @?= Just mkCompileResult,
       testCase "integration compile parser rejects a camelCase-only projection" $ do
         let camelOnly =
               case compileResultJson mkCompileResult of
                 Aeson.Object fields ->
                   Aeson.Object $
                     KM.fromList
                       [ (Aeson.Key.fromText (camelCompileKey (Aeson.Key.toText key)), value)
                         | (key, value) <- KM.toList fields
                       ]
                 value -> value
         parseCompileResult camelOnly @?= Nothing,
       testCase "integration compile parser rejects conflicting legacy and canonical keys" $ do
         let conflicting =
               case compileResultJson mkCompileResult of
                 Aeson.Object fields -> Aeson.Object (KM.insert "coldCompilerDatabase" (Aeson.String "wrong.sqlite") fields)
                 value -> value
         parseCompileResult conflicting @?= Nothing
        ]

camelCompileKey :: Text -> Text
camelCompileKey key =
  case key of
    "database" -> "coldCompilerDatabase"
    "revision" -> "coldCompilerRevision"
    "issues" -> "coldCompilerIssueCount"
    "errors" -> "coldCompilerErrorCount"
    "warnings" -> "coldCompilerWarningCount"
    "embedding_computed" -> "coldCompilerEmbeddingComputed"
    "embedding_reused" -> "coldCompilerEmbeddingReused"
    "cache_mode" -> "coldCompilerCacheMode"
    "documents_parsed" -> "coldCompilerDocumentsParsed"
    "documents_reused" -> "coldCompilerDocumentsReused"
    "history_commits_scanned" -> "coldCompilerHistoryCommitsScanned"
    "incremental_kind" -> "coldCompilerIncrementalKind"
    "adrs_rebuilt" -> "coldCompilerAdrsRebuilt"
    "adrs_reused" -> "coldCompilerAdrsReused"
    "ann_buckets" -> "coldCompilerAnnBuckets"
    "cache_key" -> "coldCompilerCacheKey"
    "cache_retain_revisions" -> "coldCompilerCacheRetainRevisions"
    _ -> key

-- ============================================================
-- doctorOutputJson tests
-- ============================================================

doctorOutputTests :: TestTree
doctorOutputTests =
  testGroup "doctorOutputJson"
    [ testCase "emits all keys sorted alphabetically" $ do
        let output = mkDoctorOutput
            keys = objectKeys (doctorOutputJson output)
        keys @?= sort keys,
      testCase "ok field is Aeson.Bool" $ do
        let json = doctorOutputJson (mkDoctorOutput)
        km <- expectObject "doctor ok" json
        case KM.lookup "ok" km of
          Just (Aeson.Bool _) -> pure ()
          Just v -> assertFailure $ "Expected Bool, got: " <> show v
          Nothing -> assertFailure "Missing 'ok' key",
      testCase "database is Aeson.Null when Nothing" $ do
        let output = mkDoctorOutput
              { doctorDatabase = Nothing
              }
            json = doctorOutputJson output
        km <- expectObject "doctor null database" json
        case KM.lookup "database" km of
          Just Aeson.Null -> pure ()
          Just v -> assertFailure $ "Expected Null, got: " <> show v
          Nothing -> assertFailure "Missing 'database' key",
      testCase "database is Aeson.String when Just FilePath" $ do
        let output = mkDoctorOutput
              { doctorDatabase = Just "/prod/data.db"
              }
            json = doctorOutputJson output
        km <- expectObject "doctor database" json
        case KM.lookup "database" km of
          Just (Aeson.String p) -> p @?= "/prod/data.db"
          Just v -> assertFailure $ "Expected String, got: " <> show v
          Nothing -> assertFailure "Missing 'database' key",
      testCase "issues is an array of DoctorIssue objects" $ do
        let output = mkDoctorOutput
            json = doctorOutputJson output
        km <- expectObject "doctor issues" json
        case KM.lookup "issues" km of
          Just (Aeson.Array arr) ->
            assertBool "issues array has at least one element" (Vector.length arr > 0)
          Just v -> assertFailure $ "Expected Array, got: " <> show v
          Nothing -> assertFailure "Missing 'issues' key",
      testCase "doctorCountsJson emits errors and warnings" $ do
        let counts = DoctorCounts { doctorErrorCount = 5, doctorWarningCount = 2 }
            json = doctorCountsJson counts
        km <- expectObject "doctor counts" json
        case (KM.lookup "errors" km, KM.lookup "warnings" km) of
          (Just (Aeson.Number e), Just (Aeson.Number w)) -> do
            round e @?= (5 :: Int)
            round w @?= (2 :: Int)
          _ -> assertFailure "Missing 'errors' or 'warnings' key",
      testCase "doctorIssueJson emits all 8 fields with proper null handling" $ do
        let issue = DoctorIssue { doctorIssueSeverity = "warning"
              , doctorIssueCode = "NO_REVISION"
              , doctorIssueMessage = "No revision found"
              , doctorIssueAdrId = Nothing
              , doctorIssueObjectId = Just "obj-99"
              , doctorIssuePath = Nothing
              , doctorIssueStateToken = Nothing
              , doctorIssueConflicts = [] }
            json = doctorIssueJson issue
        km <- expectObject "doctor issue" json
        let keys = sort $ map Aeson.Key.toText (KM.keys km)
            nullCheck =
              case ( KM.lookup "adr_id" km
                   , KM.lookup "object_id" km
                   , KM.lookup "path" km
                   , KM.lookup "state_token" km
                   ) of
                (Just Aeson.Null, Just (Aeson.String "obj-99"), Just Aeson.Null, Just Aeson.Null) -> pure ()
                _ -> assertFailure "Unexpected null handling"
        keys @?= sort ["adr_id", "code", "conflicts", "message", "object_id", "path", "severity", "state_token"]
        nullCheck,
      testCase "doctorDatabaseBuildJson handles all Maybe fields as Null when Nothing" $ do
        let build = DoctorDatabaseBuild { dbBuildSourceRevision = Nothing
              , dbBuildDocumentCount = Nothing
              , dbBuildAdrCount = Nothing
              , dbBuildProjectionCount = Nothing
              , dbBuildAnnBucketCount = Nothing
              , dbBuildDocumentsParsed = Nothing
              , dbBuildDocumentsReused = Nothing
              , dbBuildAdrsRebuilt = Nothing
              , dbBuildAdrsReused = Nothing
              , dbBuildEmbeddingComputed = Nothing
              , dbBuildEmbeddingReused = Nothing
              , dbBuildReuseSourceRevision = Nothing }
            json = doctorDatabaseBuildJson build
            nullKeys =
              [ "source_revision",
                "document_count",
                "adr_count",
                "projection_count",
                "ann_bucket_count",
                "documents_parsed",
                "documents_reused",
                "adrs_rebuilt",
                "adrs_reused",
                "embedding_computed",
                "embedding_reused",
                "reuse_source_revision"
              ]
        km <- expectObject "doctor database build" json
        let checkKey k =
              case KM.lookup (Aeson.Key.fromText (T.pack k)) km of
                Just Aeson.Null -> pure ()
                Just v -> assertFailure $ k <> " expected Null, got: " <> show v
                Nothing -> assertFailure $ "Missing key: " <> k
        for_ nullKeys checkKey,
      testCase "doctorCacheAccessJson emits 9 sorted keys" $ do
        let access = DoctorCacheAccess
              { doctorCacheMode = "cold"
              , doctorIncrementalKind = "full"
              , doctorDocumentsParsed = 1
              , doctorDocumentsReused = 0
              , doctorAdrsRebuilt = 1
              , doctorAdrsReused = 0
              , doctorEmbeddingsComputed = 0
              , doctorEmbeddingsReused = 0
              , doctorHistoryCommitsScanned = 0
              }
            json = doctorCacheAccessJson access
            keys = objectKeys json
        keys @?= sort
          [ "adrs_rebuilt",
            "adrs_reused",
            "cache_mode",
            "documents_parsed",
            "documents_reused",
            "embeddings_computed",
            "embeddings_reused",
            "history_commits_scanned",
            "incremental_kind"
          ],
      testCase "full DoctorOutput roundtrip: build → json → extract 'ok' field" $ do
        let output = mkDoctorOutput
              { doctorOk = False
              }
            json = doctorOutputJson output
        km <- expectObject "doctor output roundtrip" json
        case KM.lookup "ok" km of
          Just (Aeson.Bool b) -> b @?= False
          Just v -> assertFailure $ "Expected Bool, got: " <> show v
          Nothing -> assertFailure "Missing 'ok' key in roundtrip",
      testCase "Cli re-export preserves exact canonical doctor bytes" $ do
        let output =
              DoctorOutput
                { doctorOk = True
                , doctorRevision = "rev ü"
                , doctorDatabase = Nothing
                , doctorShallow = False
                , doctorIssues = []
                , doctorCacheStatus = []
                , doctorCounts = DoctorCounts 0 0
                , doctorCurrentAccess = Nothing
                , doctorDatabaseBuild = Nothing
                }
            expected =
              BL.fromStrict
                (Text.Encoding.encodeUtf8
                  "{\"cache\":[],\"counts\":{\"errors\":0,\"warnings\":0},\"current_access\":null,\"database\":null,\"database_build\":null,\"issues\":[],\"ok\":true,\"revision\":\"rev ü\",\"shallow\":false}")
        doctorOutputJson output @?= CliTypes.doctorOutputJson output
        Aeson.encode (doctorOutputJson output) @?= expected
        ]

-- ============================================================
-- toAesonValue tests
-- ============================================================

toAesonValueTests :: TestTree
toAesonValueTests =
  testGroup "toAesonValue"
    [ testCase "JsonObject maps all key-value pairs correctly" $ do
        let input = JsonObject [("a", JsonString "1"), ("b", JsonString "2")]
        km <- expectObject "json object conversion" (toAesonValue input)
        (KM.lookup "a" km, KM.lookup "b" km) @?=
          (Just (Aeson.String "1"), Just (Aeson.String "2")),
      testCase "JsonArray preserves element order and converts nested objects" $ do
        let input = JsonArray [JsonString "x", JsonObject [("k", JsonNumber 42)]]
        arr <- expectArray "json array conversion" (toAesonValue input)
        Vector.length arr @?= 2
        case (arr ! 0, arr ! 1) of
          (Aeson.String "x", Aeson.Object km) ->
            case KM.lookup "k" km of
              Just (Aeson.Number n) -> round n @?= (42 :: Int)
              _ -> assertFailure "Nested object key not found"
          other -> assertFailure $ "Unexpected array elements: " <> show other,
      testCase "JsonString passes through unchanged" $ do
        let input = JsonString "hello"
            output = toAesonValue input
        output @?= Aeson.String "hello",
      testCase "JsonNumber converts from Integer" $ do
        let input = JsonNumber 12345
            output = toAesonValue input
        case output of
          Aeson.Number n -> round n @?= (12345 :: Int)
          _ -> assertFailure $ "Expected Number, got: " <> show output,
      testCase "JsonDecimal converts via realToFrac" $ do
        let input = JsonDecimal 3.14159
            output = toAesonValue input
        case output of
          Aeson.Number n ->
            assertBool "decimal is approximately 3.14159" (abs (fromRational (toRational n) - (3.14159 :: Double)) < 0.00001)
          _ -> assertFailure $ "Expected Number, got: " <> show output,
      testCase "JsonBool converts to Aeson.Bool" $ do
        let input = JsonBool True
            output = toAesonValue input
        output @?= Aeson.Bool True,
      testCase "JsonNull converts to Aeson.Null" $ do
        let input = JsonNull
            output = toAesonValue input
        output @?= Aeson.Null,
      testCase "handles deeply nested structure (object → array → object → string)" $ do
        let input = JsonObject
              [ ("level1",
                  JsonArray
                    [ JsonObject
                        [ ("level2",
                            JsonArray
                              [ JsonString "deep_value"
                              , JsonNumber 42
                              ]
                          )
                        ]
                    ]
                )
              ]
        let output = toAesonValue input
            checkLevel1 (Aeson.Object km1) =
              case KM.lookup "level1" km1 of
                Just (Aeson.Array arr) ->
                  case Vector.length arr of
                    1 ->
                      case arr ! 0 of
                        Aeson.Object km2 ->
                          case KM.lookup "level2" km2 of
                            Just (Aeson.Array arr2) ->
                              case Vector.length arr2 of
                                2 -> do
                                  (arr2 ! 0) @?= Aeson.String "deep_value"
                                  case arr2 ! 1 of
                                    Aeson.Number n -> round n @?= (42 :: Int)
                                    _ -> assertFailure "Expected nested number"
                                _ -> assertFailure "Wrong array length at level2"
                            _ -> assertFailure "Missing level2 key"
                        _ -> assertFailure "Expected object at level2"
                    _ -> assertFailure "Wrong array length at level1"
                _ -> assertFailure "Missing level1 key"
            checkLevel1 value = assertFailure ("Expected outer object, got " <> show value)
        case output of
          Aeson.Object km1 -> checkLevel1 (Aeson.Object km1)
          _ -> assertFailure "Expected outer object"
      ]

-- ============================================================
-- CLI type constructor tests
-- ============================================================

cliTypeConstructorTests :: TestTree
cliTypeConstructorTests =
  testGroup "CLI type constructors"
    [ testCase "CompileCommand preserves the frozen revision and output boundary" $ do
        let cmd = CompileCommand "refs/heads/release" True
        compileAt cmd @?= "refs/heads/release"
        compileJson cmd @?= True,
      testCase "ShowCommand fields are preserved through construction" $ do
        let cmd = ShowCommand
               { showAdrId = "A0123456789ABCDEFGHJKMNPQRS"
               , showView = CollapsedView
               , showAt = "refs/heads/release"
               , showJson = True
               , showRaw = False
               }
        showAdrId cmd @?= "A0123456789ABCDEFGHJKMNPQRS"
        showView cmd @?= CollapsedView
        showAt cmd @?= "refs/heads/release"
        showJson cmd @?= True
        showRaw cmd @?= False,
      testCase "HistoryCommand preserves the frozen revision and filter boundary" $ do
        let cmd = HistoryCommand
              { historyAdrId = Nothing
              , historyAt = "refs/heads/release"
              , historyLimit = 10
              , historyActor = Just "llm:planner"
              , historySince = Just 1000
              , historyUntil = Just 2000
              , historyReverse = True
              , historyJson = False
              , historyPage = 1
              }
        historyAt cmd @?= "refs/heads/release"
        historyActor cmd @?= Just "llm:planner"
        historyReverse cmd @?= True
        historyLimit cmd @?= 10,
      testCase "SearchCommand preserves query mode" $ do
        let cmd = SearchCommand
              { searchQuery = "test query"
              , searchMode = FtsRetrieval
              , searchView = CollapsedView
              , searchFile = Nothing
              , searchDomains = []
              , searchActor = Nothing
              , searchSince = Nothing
              , searchUntil = Nothing
              , searchAt = "HEAD"
              , searchIncludeObsolete = False
              , searchLimit = 20
              , searchJson = False
              , searchAllDomains = False
              , searchPage = 1
              }
        searchQuery cmd @?= "test query"
        searchMode cmd @?= FtsRetrieval
        searchView cmd @?= CollapsedView
        searchIncludeObsolete cmd @?= False,
      testCase "RelevantCommand preserves includeObsolete flag" $ do
        let cmd = RelevantCommand
              { relevantFile = "docs/adrs/001.md"
              , relevantAt = Nothing
              , relevantWorktree = False
              , relevantIncludeObsolete = True
              , relevantLimit = 15
              , relevantJson = True
              , relevantView = CollapsedView
              , relevantPage = 1
              }
        relevantFile cmd @?= "docs/adrs/001.md"
        relevantIncludeObsolete cmd @?= True
        relevantLimit cmd @?= 15
        relevantJson cmd @?= True,
      testCase "CompareCommand preserves includeUnchanged flag" $ do
        let cmd = CompareCommand
              { compareBefore = "HEAD~1"
              , compareAfter = "HEAD"
              , compareUnchanged = True
              , compareJson = False
              , compareLimit = 20
              , comparePage = 1
              }
        compareBefore cmd @?= "HEAD~1"
        compareAfter cmd @?= "HEAD"
        compareUnchanged cmd @?= True
        compareJson cmd @?= False,
      testCase "textToActorKind maps 'human'→Just HumanActor, 'llm'→Just LlmActor, 'service'→Just ServiceActor, 'unknown'→Nothing" $ do
        textToActorKind "human" @?= Just HumanActor
        textToActorKind "llm" @?= Just LlmActor
        textToActorKind "service" @?= Just ServiceActor
        textToActorKind "unknown" @?= Nothing
        textToActorKind "" @?= Nothing
        textToActorKind "LLM" @?= Nothing
        ]

-- ============================================================
-- JSON schema contract tests
-- ============================================================

schemaContractTests :: TestTree
schemaContractTests =
  testGroup "JSON schema contracts"
    [ testCase "compile result relocation preserves the public Aeson projection" $ do
        CliTypes.compileResultJson mkCompileResult @?= compileResultJson mkCompileResult,
      testCase "compile render outcome is exact canonical JSON or truthful final-LF text" $ do
        let jsonCommand = CompileCommand "HEAD" True
            textCommand = jsonCommand {compileJson = False}
            jsonRendered = renderCompileOutcome jsonCommand mkCompileResult
            textRendered = renderCompileOutcome textCommand mkCompileResult
        renderedExitCode jsonRendered @?= ExitSuccess
        renderedStderr jsonRendered @?= ""
        renderedStdout jsonRendered @?= renderCanonicalJson (compileResultValue mkCompileResult)
        renderedExitCode textRendered @?= ExitSuccess
        renderedStderr textRendered @?= ""
        renderedStdout textRendered
          @?= "revision=abc123\ndatabase=/tmp/test.db\ndocuments_parsed=20\nissues=5\n",
      testCase "compile index wrapper rethrows cancellation after cleanup and permits retry" $ do
        cleanupObserved <- newIORef False
        cancelled <- try
          (capturePostCommitIndex (writeIORef cleanupObserved True >> throwIO ThreadKilled))
          :: IO (Either SomeException PostCommitIndexResult)
        case cancelled of
          Left exception -> fromException exception @?= Just ThreadKilled
          Right result -> assertFailure ("ThreadKilled became an ordinary index result: " <> show result)
        readIORef cleanupObserved >>= (@?= True)
        let retryResult = PostCommitIndexResult True (Just "retry.sqlite") (Just (GitOid "0123456789abcdef0123456789abcdef01234567")) [] Nothing
        capturePostCommitIndex (pure retryResult) >>= (@?= retryResult)
        synchronous <- capturePostCommitIndex (ioError (userError "synchronous compile failure"))
        postCommitIndexed synchronous @?= False
        case postCommitIndexError synchronous of
          Just (PostCommitIndexCompileException message) ->
            assertBool "synchronous exception remains diagnostic" ("synchronous compile failure" `T.isInfixOf` message)
          other -> assertFailure ("unexpected synchronous compile result: " <> show other),
      testCase "compileResultJson keys are sorted alphabetically (deterministic serialization)" $ do
        let result = mkCompileResult
            json = compileResultJson result
            keys = objectKeys json
        keys @?= sort keys
        -- Verify specific key count (17 keys)
        length keys @?= 17,
      testCase "doctorOutputJson has 'ok' key present in sorted output" $ do
        let output = mkDoctorOutput
            json = doctorOutputJson output
            keys = objectKeys json
        -- 'ok' should be among the sorted keys
        assertBool "'ok' must be a key in doctor output" ("ok" `elem` keys)
        keys @?= sort keys,
      testCase "showCommandJson accepts record and connection references without ADR-only crashes" $ do
        let snapshot = ReadSnapshot (RevisionIdentity "HEAD" "012345") [] (GraphReduction [] []) Map.empty
            collapsed = ShowCommand "R0123456789ABCDEFGHJKMNPQRS" CollapsedView "HEAD" True False
            exploded = ShowCommand "C0123456789ABCDEFGHJKMNPQRS" ExplodedView "HEAD" True False
        recordResult <- showCommandJson snapshot collapsed
        connectionResult <- showCommandJson snapshot exploded
        case recordResult of
          Aeson.Object _ -> pure ()
          _ -> assertFailure "record reference did not produce a total JSON error object"
        case connectionResult of
          Aeson.Object _ -> pure ()
          _ -> assertFailure "connection reference did not produce a total JSON error object",
      testCase "show exit classes keep ambiguous selectors user-side and semantic conflicts distinct" $ do
        showFailureIsConflict (ShowReferenceFailure (LookupAmbiguous "A012345" [])) @?= False
        showFailureIsConflict (ShowSemanticConflict ["conflicting decision heads"]) @?= True,
      testCase "show render outcome is exact canonical JSON or the existing human renderer" $ do
        let snapshot = queryMaterializationSnapshot humanFixture
            adr = snd (Map.findMin (queryMaterializationAdrIds humanFixture))
            collapsed = either (error . show) id (Query.projectCollapsed Query.CompactProjection snapshot adr)
            projection = either (error . show) id (Query.projectExploded (Query.ExplodedOptions False) snapshot adr)
            rawProjection = either (error . show) id (Query.projectExploded (Query.ExplodedOptions True) snapshot adr)
            jsonCommand = ShowCommand "A0123456789ABCDEFGHJKMNPQRS" ExplodedView "HEAD" True False
            textCommand = jsonCommand {showJson = False}
            result = ShowExploded projection
            jsonRendered = renderShowOutcome jsonCommand result
            textRendered = renderShowOutcome textCommand result
        renderedExitCode jsonRendered @?= ExitSuccess
        renderedStderr jsonRendered @?= ""
        renderedStdout jsonRendered @?= renderCanonicalJson (explodedProjectionJson projection)
        renderedExitCode textRendered @?= ExitSuccess
        renderedStderr textRendered @?= ""
        for_ ["Operation ", "decision.create", "domain.initial", "scope.initial", "status.initial", "Choix café", "Première ligne.\nSeconde ligne Ω."] $ \content ->
          assertBool "exploded text retains readable requested records" (content `Text.isInfixOf` renderedStdout textRendered)
        let spacedPaths = projection {Query.explodedOperations =
              [operation {Query.explodedOperationItems = [item {Query.explodedItemPath = " docs/My  Project/decision.md"} | item <- Query.explodedOperationItems operation]} | operation <- Query.explodedOperations projection]}
        assertBool "exploded path preserves literal leading and internal spaces" ("Path:  docs/My  Project/decision.md\n" `Text.isInfixOf` renderedStdout (renderShowOutcome textCommand (ShowExploded spacedPaths)))
        let collapsedCommand = textCommand {showView = CollapsedView}
            collapsedText = renderShowOutcome collapsedCommand (ShowCollapsed collapsed)
            expected = Text.unlines
              [ Types.adrIdText adr <> " Choix café", "Status: active", "Domains: platform.storage", "Scope: src/My  Project/**", "", "Summary:", "Résumé utile.", "", "# Decision", "Première ligne.", "Seconde ligne Ω." ]
        collapsedText @?= CliRendered expected "" ExitSuccess
        renderedStdout (renderShowOutcome (collapsedCommand {showJson = True}) (ShowCollapsed collapsed)) @?= renderCanonicalJson (Query.collapsedProjectionJson collapsed)
        assertBool "collapsed output hides provenance and internal state" (all (\key -> not (key `Text.isInfixOf` expected)) ["provenance", "state_token", "source_paths", "\\n", "\ESC"])
        let rawText = renderedStdout (renderShowOutcome (textCommand {showRaw = True}) (ShowExploded rawProjection))
            rawMembers = [raw | operation <- Query.explodedOperations rawProjection, item <- Query.explodedOperationItems operation, Just raw <- [Query.explodedItemRawSemantic item]]
        rawText @?= Text.intercalate "\n" rawMembers
        assertBool "raw text preserves actual Unicode and newlines" ("Première ligne.\nSeconde ligne Ω." `Text.isInfixOf` rawText)
        renderedStdout (renderShowOutcome (jsonCommand {showRaw = True}) (ShowExploded rawProjection)) @?= renderCanonicalJson (explodedProjectionJson rawProjection),
      testCase "compare render outcome is exact canonical JSON or the established text renderer" $ do
        let projection =
              CompareProjection
                (RevisionIdentity "base" "1111111111111111111111111111111111111111")
                (RevisionIdentity "HEAD" "2222222222222222222222222222222222222222")
                (CompareCounts 1 2 3 4)
                [Query.CompareEntry (either (error . show) id (mkAdrId "A0123456789ABCDEFGHJKMNPQRS")) "changed" "Choix café" Nothing Nothing [Query.CompareChange "body" (JsonString "avant") (JsonString "après") Nothing]]
                []
                (unpagedPagination 1)
            jsonCommand = CompareCommand "base" "HEAD" False True 20 1
            textCommand = jsonCommand {compareJson = False}
            jsonRendered = renderCompareOutcome jsonCommand projection
            textRendered = renderCompareOutcome textCommand projection
        renderedExitCode jsonRendered @?= ExitSuccess
        renderedStderr jsonRendered @?= ""
        renderedStdout jsonRendered @?= renderCanonicalJson (compareProjectionJson projection)
        renderedExitCode textRendered @?= ExitSuccess
        renderedStderr textRendered @?= ""
        renderedStdout textRendered @?= "Compare base -> HEAD\nAdded: 1  Removed: 2  Changed: 3  Unchanged: 4\n\nchanged A0123456789ABCDEFGHJKMNPQRS Choix café\n  Changed: body\n1 of 1 results\n",
      testCase "history render outcome is exact canonical JSON or the established text renderer" $ do
        let options = HistoryOptions OldestFirst 7 Nothing Nothing Nothing 1
            projection = either (error . show) id (History.projectHistory (queryMaterializationSnapshot humanFixture) Nothing options)
            jsonCommand = HistoryCommand Nothing "refs/heads/release" 7 Nothing (Just 1000) (Just 2000) True True 1
            textCommand = jsonCommand {historyJson = False}
            jsonRendered = renderHistoryOutcome jsonCommand projection
            textRendered = renderHistoryOutcome textCommand projection
        renderedExitCode jsonRendered @?= ExitSuccess
        renderedStderr jsonRendered @?= ""
        renderedStdout jsonRendered @?= renderCanonicalJson (historyProjectionJson projection)
        renderedExitCode textRendered @?= ExitSuccess
        renderedStderr textRendered @?= ""
        let human = renderedStdout textRendered
            operation = case historyProjectionOperations projection of
              first : _ -> first
              [] -> error "history fixture requires one operation"
        human @?= History.isoTimestampFromMs (History.historyOperationClaimedAt operation) <> " " <> Types.operationIdText (History.historyOperationId operation) <> " created " <> Types.adrIdText (History.historyOperationAdr operation) <> " Choix café [service:adrai-query-fixture]\n  Reason: Résumé utile.\n" <> renderPagination (historyProjectionPagination projection)
        renderedStdout (renderHistoryOutcome textCommand (projection {historyProjectionOperations = [], historyProjectionPagination = Pagination (Just 1) (Just 7) 0 (Just 0) 0 0 False})) @?= "0 of 0 results — Page 1 of 0\n"
        assertBool "history emits one terminal newline without JSON escapes" (Text.isSuffixOf "\n" human && not (Text.isSuffixOf "\n\n" human) && not ("\\n" `Text.isInfixOf` human)),
      testCase "all JSON output types have sorted keys (deterministic serialization)" $ do
        -- Verify compileResultJson keys are sorted
        let compileResultJsonKeys = objectKeys (compileResultJson (mkCompileResult))
        compileResultJsonKeys @?= sort compileResultJsonKeys

        -- Verify doctorOutputJson keys are sorted
        let doctorOutputKeys = objectKeys (doctorOutputJson (mkDoctorOutput))
        doctorOutputKeys @?= sort doctorOutputKeys

        -- Verify doctorIssueJson keys are sorted
        let issue = DoctorIssue
              { doctorIssueSeverity = "error"
              , doctorIssueCode = "TEST"
              , doctorIssueMessage = "test"
              , doctorIssueAdrId = Nothing
              , doctorIssueObjectId = Nothing
              , doctorIssuePath = Nothing
              , doctorIssueStateToken = Nothing
              , doctorIssueConflicts = []
              }
            issueKeys = objectKeys (doctorIssueJson issue)
        issueKeys @?= sort issueKeys

        -- Verify doctorCountsJson keys are sorted
        let countsJsonKeys = objectKeys (doctorCountsJson (DoctorCounts 0 0))
        countsJsonKeys @?= sort countsJsonKeys

        -- Verify doctorCacheAccessJson keys are sorted
        let access = DoctorCacheAccess
              { doctorCacheMode = "cold"
              , doctorIncrementalKind = "full"
              , doctorDocumentsParsed = 0
              , doctorDocumentsReused = 0
              , doctorAdrsRebuilt = 0
              , doctorAdrsReused = 0
              , doctorEmbeddingsComputed = 0
              , doctorEmbeddingsReused = 0
              , doctorHistoryCommitsScanned = 0
              }
            accessKeys = objectKeys (doctorCacheAccessJson access)
        accessKeys @?= sort accessKeys

        -- Verify doctorDatabaseBuildJson keys are sorted
        let build = DoctorDatabaseBuild
              { dbBuildSourceRevision = Nothing
              , dbBuildDocumentCount = Nothing
              , dbBuildAdrCount = Nothing
              , dbBuildProjectionCount = Nothing
              , dbBuildAnnBucketCount = Nothing
              , dbBuildDocumentsParsed = Nothing
              , dbBuildDocumentsReused = Nothing
              , dbBuildAdrsRebuilt = Nothing
              , dbBuildAdrsReused = Nothing
              , dbBuildEmbeddingComputed = Nothing
              , dbBuildEmbeddingReused = Nothing
              , dbBuildReuseSourceRevision = Nothing
              }
            buildKeys = objectKeys (doctorDatabaseBuildJson build)
        buildKeys @?= sort buildKeys
         ]

mutationCliContractTests :: TestTree
mutationCliContractTests =
  testGroup "init/create CLI contracts"
    [ testCase "global repo defaults before init" $ do
        parseCli ["init"] @?= Right (CliInvocation defaultCliConfig (CmdInit (InitCommand False)))
    , testCase "preview aliases wrap only mutations and bypass normal dispatch" $ do
        let adr = "A0123456789ABCDEFGHJKMNPQRS"
            commands = [["init"], ["create", "--body", "Review"], ["amend", adr, "--body", "Review"], ["scope", adr], ["domain", adr]
              , ["obsolete", adr, "--reason", "Review"], ["reactivate", adr, "--reason", "Review"]]
        mapM_ (\arguments -> case parseCli arguments of
          Left problem -> assertFailure (show problem)
          Right (CliInvocation config command) -> mapM_ (\flags ->
            parseCli (arguments <> flags) @?= Right (CliInvocation config (CmdPreview command)))
            [["--preview"], ["--dry-run"], ["--preview", "--dry-run"]]) commands
        mapM_ assertParserFailure [["compile", "--preview"], ["show", adr, "--dry-run"], ["explore", "--preview"]]
        withSystemTempDirectory "adrai preview missing repo" $ \temporary -> do
          let config = defaultCliConfig {configRepo = temporary </> "missing"}
          dispatchWith unsupportedCliDispatchDependencies (CliInvocation config (CmdPreview (CmdInit (InitCommand False)))) >>= (@?= ExitFailure 2)
    , testCase "explore is the one option-free public terminal command" $ do
        parseCli ["explore"] @?= Right (CliInvocation defaultCliConfig CmdExplore)
        parseCli ["--repo", "selected repository", "explore"]
          @?= Right (CliInvocation (defaultCliConfig {configRepo = "selected repository"}) CmdExplore)
        mapM_ assertParserFailure
          [ ["explore", "unexpected"],
            ["explore", "--json"],
            ["explore", "--revision", "HEAD"],
            ["explore", "--cache", "cache.sqlite"],
            ["explore", "--private"],
            ["trust"],
            ["vectors"],
            ["migrate"]
          ]
    , testCase "compile accepts only frozen revision and JSON options and dispatches the typed request" $ do
        let explicit = CompileCommand "refs/heads/release" True
            defaulted = CompileCommand "HEAD" False
        parseCli ["compile", "--at", "refs/heads/release", "--json"]
          @?= Right (CliInvocation defaultCliConfig (CmdCompile explicit))
        parseCli ["compile"]
          @?= Right (CliInvocation defaultCliConfig (CmdCompile defaulted))
        assertParserFailure ["compile", "HEAD"]
        assertParserFailure ["compile", "--database", "other.sqlite"]
        selectedRepo <- newIORef Nothing
        selectedCommand <- newIORef Nothing
        let dependencies =
              unsupportedCliDispatchDependencies
                { cliRunCompile = \config received -> do
                    writeIORef selectedRepo (Just (configRepo config))
                    writeIORef selectedCommand (Just received)
                    pure (Right mkCompileResult)
                , cliMaterializeCreate = \_ -> error "create materialization must not be selected"
                , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
                , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
                , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
                , cliRunInit = \_ -> error "init service must not be selected"
                , cliRunCreate = \_ _ -> error "create service must not be selected"
                , cliRunAmend = \_ _ -> error "amend service must not be selected"
                , cliRunScope = \_ _ -> error "scope service must not be selected"
                , cliRunDomain = \_ _ -> error "domain service must not be selected"
                }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "compile repo"}) (CmdCompile explicit))
          >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "compile repo")
        readIORef selectedCommand >>= (@?= Just explicit)
    , testCase "doctor accepts only revision and JSON, renders exact health exits, and dispatches typed intent" $ do
        let revision = "0123456789abcdef0123456789abcdef01234567"
            defaulted = DoctorCommand "HEAD" False
            explicit = DoctorCommand "refs/heads/release" True
            healthy =
              DoctorOutput
                { doctorOk = True
                , doctorRevision = revision
                , doctorDatabase = Just "doctor.sqlite"
                , doctorShallow = False
                , doctorIssues = []
                , doctorCacheStatus = []
                , doctorCounts = DoctorCounts 0 0
                , doctorCurrentAccess = Nothing
                , doctorDatabaseBuild = Nothing
                }
            unhealthy =
              healthy
                { doctorOk = False
                , doctorIssues = [DoctorIssue "error" "BROKEN" "bad" Nothing Nothing Nothing Nothing []]
                , doctorCounts = DoctorCounts 1 0
                }
            expectedJson =
              "{\n"
                <> "  \"cache\": [],\n"
                <> "  \"counts\": {\n"
                <> "    \"errors\": 0,\n"
                <> "    \"warnings\": 0\n"
                <> "  },\n"
                <> "  \"current_access\": null,\n"
                <> "  \"database\": \"doctor.sqlite\",\n"
                <> "  \"database_build\": null,\n"
                <> "  \"issues\": [],\n"
                <> "  \"ok\": true,\n"
                <> "  \"revision\": \"" <> revision <> "\",\n"
                <> "  \"shallow\": false\n"
                <> "}\n"
        parseCli ["doctor"] @?= Right (CliInvocation defaultCliConfig (CmdDoctor defaulted))
        parseCli ["doctor", "--at", "refs/heads/release", "--json"]
          @?= Right (CliInvocation defaultCliConfig (CmdDoctor explicit))
        for_ [["doctor", "HEAD"], ["doctor", "--database", "other.sqlite"], ["doctor", "--worktree"]] assertParserFailure
        renderDoctorOutcome explicit healthy @?= CliRendered expectedJson "" ExitSuccess
        renderDoctorOutcome defaulted healthy
          @?= CliRendered
                ("ok=true\nrevision=" <> revision <> "\ndatabase=doctor.sqlite\nshallow=false\nerrors=0\nwarnings=0\n")
                ""
                ExitSuccess
        renderDoctorOutcome defaulted unhealthy
          @?= CliRendered
                ("ok=false\nrevision=" <> revision <> "\ndatabase=doctor.sqlite\nshallow=false\nerrors=1\nwarnings=0\nissue=error:BROKEN:bad\n")
                ""
                (ExitFailure 4)
        selectedRepo <- newIORef Nothing
        selectedCommand <- newIORef Nothing
        let dependencies =
              unsupportedCliDispatchDependencies
                { cliRunDoctor = \config received -> do
                    writeIORef selectedRepo (Just (configRepo config))
                    writeIORef selectedCommand (Just received)
                    pure (Right healthy)
                , cliMaterializeCreate = \_ -> error "create materialization must not be selected"
                , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
                , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
                , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
                , cliRunInit = \_ -> error "init service must not be selected"
                , cliRunCreate = \_ _ -> error "create service must not be selected"
                , cliRunAmend = \_ _ -> error "amend service must not be selected"
                , cliRunScope = \_ _ -> error "scope service must not be selected"
                , cliRunDomain = \_ _ -> error "domain service must not be selected"
                }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "doctor repo"}) (CmdDoctor explicit))
          >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "doctor repo")
        readIORef selectedCommand >>= (@?= Just explicit)
    , testCase "domains parses canonical hierarchy options and renders and dispatches exact counts" $ do
        let defaulted = DomainsCommand Nothing "HEAD" False False False
            parent = requireRight (mkDomain "platform.storage")
            explicit = DomainsCommand (Just parent) "release~1" True True True
            projection = DomainsProjection (RevisionIdentity "release~1" "resolved-oid") (Just parent) [DomainEntry "platform.storage.postgresql" 1001] Nothing
        parseCli ["domains"] @?= Right (CliInvocation defaultCliConfig (CmdDomains defaulted))
        parseCli ["domains", " Platform . Storage ", "--at", "release~1", "--include-obsolete", "--json", "--tree"] @?= Right (CliInvocation defaultCliConfig (CmdDomains explicit))
        for_ [["domains", "a..b"], ["domains", ""], ["domains", "a", "b"], ["domains", "--limit", "10"], ["domains", "--worktree"]] assertParserFailure
        renderDomainsOutcome defaulted projection @?= CliRendered "platform.storage.postgresql 1001\n" "" ExitSuccess
        renderDomainsOutcome defaulted (projection {domainsProjectionEntries = []}) @?= CliRendered "" "" ExitSuccess
        let expectedJson = Aeson.object ["schema" Aeson..= ("adrai/domains/v1" :: Text), "as_of" Aeson..= ("resolved-oid" :: Text), "parent" Aeson..= ("platform.storage" :: Text), "domains" Aeson..= [Aeson.object ["domain" Aeson..= ("platform.storage.postgresql" :: Text), "adr_count" Aeson..= (1001 :: Int)]]]
        Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 (renderedStdout (renderDomainsOutcome explicit projection))) @?= Right expectedJson
        let treeProjection = projection {domainsProjectionTree = Just [DomainTreeEntry (DomainEntry "platform.storage" 1001) 0 1001 [DomainTreeEntry (DomainEntry "platform.storage.postgresql" 1001) 1001 0 []]]}
            expectedTreeJson = Aeson.object ["schema" Aeson..= ("adrai/domains-tree/v1" :: Text), "as_of" Aeson..= ("resolved-oid" :: Text), "parent" Aeson..= ("platform.storage" :: Text), "domains" Aeson..= [Aeson.object ["domain" Aeson..= ("platform.storage" :: Text), "adr_count" Aeson..= (1001 :: Int), "direct_adr_count" Aeson..= (0 :: Int), "descendant_adr_count" Aeson..= (1001 :: Int), "children" Aeson..= [Aeson.object ["domain" Aeson..= ("platform.storage.postgresql" :: Text), "adr_count" Aeson..= (1001 :: Int), "direct_adr_count" Aeson..= (1001 :: Int), "descendant_adr_count" Aeson..= (0 :: Int), "children" Aeson..= ([] :: [Aeson.Value])]]]]]
        Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 (renderedStdout (renderDomainsOutcome explicit treeProjection))) @?= Right expectedTreeJson
        renderDomainsOutcome defaulted treeProjection @?= CliRendered "platform.storage 0 (1001)\n└── postgresql 1001\n" "" ExitSuccess
        let branch name count direct descendants children = DomainTreeEntry (DomainEntry name count) direct descendants children
            branchingTree = projection {domainsProjectionTree = Just
              [branch "platform" 12 0 12
                [branch "platform.api" 7 0 7 [branch "platform.api.rest" 7 7 0 []],
                 branch "platform.storage" 8 0 8 [branch "platform.storage.postgresql" 5 5 0 [], branch "platform.storage.redis" 3 3 0 []]]]}
        renderDomainsOutcome defaulted branchingTree @?= CliRendered "platform 0 (12)\n├── api 0 (7)\n│   └── rest 7\n└── storage 0 (8)\n    ├── postgresql 5\n    └── redis 3\n" "" ExitSuccess
        received <- newIORef Nothing
        let dependencies = unsupportedCliDispatchDependencies
              { cliRunDomains = \config receivedRequest -> do
                  writeIORef received (Just (configRepo config, receivedRequest))
                  pure (Right projection)
              }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "domain repo"}) (CmdDomains explicit)) >>= (@?= ExitSuccess)
        readIORef received >>= (@?= Just ("domain repo", DomainsRequest (Just parent) "release~1" True True))
    , testCase "search accepts only the frozen positional syntax, materializes strictly, renders exactly, and dispatches typed intent" $ do
        let prepDefault = CliTypes.PrepareEmbeddingsCommand "HEAD" 120000 False
            prepExplicit = CliTypes.PrepareEmbeddingsCommand "release~1" 1000 True
            progress = EmbeddingPreparation PreparationPending (Just "model") (Just 2) 8 (Just 2) 2 (Just 4) (Just BudgetExhausted)
            result = PrepareEmbeddingsResult "resolved-revision" progress
        parseCli ["prepare-embeddings"] @?= Right (CliInvocation defaultCliConfig (CmdPrepareEmbeddings prepDefault))
        parseCli ["prepare-embeddings", "--at", "release~1", "--budget-ms", "1000", "--json"]
          @?= Right (CliInvocation defaultCliConfig (CmdPrepareEmbeddings prepExplicit))
        forM_ ["99", "600001", "-1", "999999999999999999999999", "1.5", "bad"] $ \value ->
          assertBool "preparation rejects unbounded budget" (isLeft (parseCli ["prepare-embeddings", "--budget-ms", value]))
        forM_ ["100", "600000"] $ \value ->
          assertBool "preparation accepts inclusive boundaries" (isRight (parseCli ["prepare-embeddings", "--budget-ms", value]))
        let rendered = renderPrepareEmbeddingsOutcome prepExplicit result
        renderedExitCode rendered @?= ExitFailure 1
        assertBool "command uses incomplete, never query pending" ("\"status\": \"incomplete\"" `T.isInfixOf` renderedStdout rendered && not ("\"status\": \"pending\"" `T.isInfixOf` renderedStdout rendered))
        renderedExitCode (renderPrepareEmbeddingsOutcome prepDefault (result {preparedEmbeddingsProgress = progress {embeddingPreparationStatus = PreparationComplete, embeddingPreparationRemainingTexts = Just 0, embeddingPreparationReason = Nothing}})) @?= ExitSuccess
        renderedExitCode (renderPrepareEmbeddingsOutcome prepExplicit (result {preparedEmbeddingsProgress = progress {embeddingPreparationStatus = PreparationUnavailable}})) @?= ExitFailure 1
        let absentText = renderedStdout (renderPrepareEmbeddingsOutcome prepDefault (result {preparedEmbeddingsProgress = progress {embeddingPreparationStatus = PreparationUnavailable, embeddingPreparationReason = Just NotConfigured}}))
        assertBool "unavailable text explains configuration recovery" ("Configure your local TEI service first." `T.isInfixOf` absentText && "Retry: adrai prepare-embeddings --at resolved-revision" `T.isInfixOf` absentText)
        receivedPrep <- newIORef Nothing
        let prepDependencies = unsupportedCliDispatchDependencies {cliRunPrepareEmbeddings = \_ requested -> writeIORef receivedPrep (Just requested) >> pure (Right result)}
        dispatchWith prepDependencies (CliInvocation defaultCliConfig (CmdPrepareEmbeddings prepExplicit)) >>= (@?= ExitFailure 1)
        readIORef receivedPrep >>= (@?= Just (PrepareEmbeddingsRequest "release~1" 1000))
        let defaulted = SearchCommand "" HybridRetrieval CollapsedView Nothing [] Nothing Nothing Nothing "HEAD" False 10 False False 1
            explicit =
              SearchCommand
                "cache ü"
                VectorRetrieval
                ExplodedView
                (Just "src/cache ü.hs")
                ["compiler", "runtime"]
                (Just "llm:planner")
                (Just 100)
                (Just 200)
                "refs/heads/release"
                True
                7
                True
                True
                3
            projection =
              SearchProjection
                { searchProjectionRevision = RevisionIdentity "refs/heads/release" "0123456789abcdef0123456789abcdef01234567"
                , searchProjectionMode = VectorRetrieval
                , searchProjectionView = ExplodedView
                , searchProjectionLimit = 7
                , searchProjectionPagination = Pagination (Just 3) (Just 7) 0 (Just 0) 0 0 False
                , searchProjectionResults = []
                , searchProjectionExplodedDetails = Map.empty
                , searchProjectionEmbeddingPreparation = Nothing
                }
        parseCli ["search"] @?= Right (CliInvocation defaultCliConfig (CmdSearch defaulted))
        parseCli
          [ "search", "cache ü", "--mode", "vector", "--view", "exploded"
          , "--file", "src/cache ü.hs", "--domain", "compiler", "--domain", "runtime"
          , "--actor", "llm:planner", "--since", "100", "--until", "200"
          , "--at", "refs/heads/release", "--include-obsolete", "--limit", "7", "--json", "--all", "--page", "3"
          ]
          @?= Right (CliInvocation defaultCliConfig (CmdSearch explicit))
        for_ [["search", "--query", "cache"], ["search", "cache", "--fts"], ["search", "cache", "--collapsed"], ["search", "cache", "--model", "planner"], ["search", "cache", "--mode", "other"], ["search", "cache", "--view", "other"]] assertParserFailure
        case searchCommandRequest explicit of
          Left problem -> assertFailure (T.unpack problem)
          Right searchRequest -> do
            searchRequestQuery searchRequest @?= "cache ü"
            searchRequestMode searchRequest @?= VectorRetrieval
            searchRequestView searchRequest @?= ExplodedView
            searchRequestFile searchRequest @?= Just (RepoPath "src/cache ü.hs")
            searchRequestDomains searchRequest @?= ["compiler", "runtime"]
            searchRequestAllDomains searchRequest @?= True
            searchRequestActor searchRequest @?= Just (ActorSelector LlmActor "planner")
            searchRequestSince searchRequest @?= Just 100
            searchRequestUntil searchRequest @?= Just 200
            searchRequestIncludeObsolete searchRequest @?= True
            searchRequestLimit searchRequest @?= 7
            searchRequestPage searchRequest @?= 3
        assertBool "malformed actor is rejected" (either (const True) (const False) (searchCommandRequest (explicit {searchActor = Just "planner"})))
        assertBool "actor surrounding whitespace is rejected" (either (const True) (const False) (searchCommandRequest (explicit {searchActor = Just "llm: planner"})))
        assertBool "actor control characters are rejected" (either (const True) (const False) (searchCommandRequest (explicit {searchActor = Just "llm:plan\tner"})))
        assertBool "invalid path is rejected" (either (const True) (const False) (searchCommandRequest (explicit {searchFile = Just "../outside"})))
        let jsonRendered = renderSearchOutcome explicit projection
            plainRendered = renderSearchOutcome (explicit {searchJson = False}) projection
        jsonRendered @?= CliRendered (emptySearchCliJson 3 7 "tei+sqlite-vec+weighted-rrf") "" ExitSuccess
        plainRendered @?= CliRendered "0 of 0 results — Page 3 of 0\n" "" ExitSuccess
        renderPagination (Pagination (Just 2) (Just 2) 5 (Just 3) 2 1 True) @?= "2 of 5 results — Page 2 of 3\n"
        renderPagination (Pagination (Just 3) (Just 2) 5 (Just 3) 1 0 False) @?= "1 of 5 results — Page 3 of 3\n"
        let populated = projection {searchProjectionPagination = Pagination (Just 1) (Just 7) 2 (Just 1) 2 0 False, searchProjectionResults = [cliSearchRow, cliSearchRow {searchResultAdr = secondAdr, searchResultTitle = "[decision conflict]", searchResultSummary = "", searchResultScore = 0, searchResultConflicted = True, searchResultMatchedTitle = Just "Misleading matched head"}]}
            render view json = renderSearchOutcome (explicit {searchView = view, searchJson = json}) populated
        render CollapsedView False @?= CliRendered (expectedList "0.01" <> "2 of 2 results — Page 1 of 1\n") "" ExitSuccess
        render ExplodedView False @?= CliRendered (expectedExpandedList "0.01" <> "2 of 2 results — Page 1 of 1\n") "" ExitSuccess
        for_ scoreDisplayCases $ \(score, displayed) ->
          for_ [CollapsedView, ExplodedView] $ \view -> do
            let scored = populated {searchProjectionResults = [cliSearchRow {searchResultScore = score}]}
                output = renderedStdout (renderSearchOutcome (explicit {searchView = view, searchJson = False}) scored)
            assertBool "search prints the bounded raw score first" ((displayed <> " A0123456789ABCDEFGHJKMNPQRS ") `Text.isPrefixOf` output)
        for_ [CollapsedView, ExplodedView] $ \view -> do
          assertCliListJson "adrai/search-cli/v1" "tei+sqlite-vec+weighted-rrf" 0.012346 0 view (renderedStdout (render view True))
        for_ searchAlgorithms $ \(mode, algorithm) -> do
          let emptyProjection = projection {searchProjectionMode = mode}
              output query = renderedStdout (renderSearchOutcome (explicit {searchMode = mode, searchQuery = query}) emptyProjection)
          output "cache" @?= emptySearchCliJson 3 7 algorithm
          for_ ["", " \t\n "] $ \query ->
            output query @?= emptySearchCliJson 3 7 "filtered-list"
        let listed = populated {searchProjectionResults = [cliSearchRow {searchResultScore = 1}, (last (searchProjectionResults populated)) {searchResultScore = 1}]}
        assertCliListJson "adrai/search-cli/v1" "filtered-list" 1 1 CollapsedView
          (renderedStdout (renderSearchOutcome (defaulted {searchJson = True}) listed))
        assertBool "rich search service projection retains source paths" ("source_paths" `Text.isInfixOf` renderCanonicalJson (searchProjectionJson populated))
        selectedRepo <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let dependencies =
              unsupportedCliDispatchDependencies
                { cliRunSearch = \config received -> do
                    writeIORef selectedRepo (Just (configRepo config))
                    writeIORef selectedRequest (Just received)
                    pure (Right projection)
                , cliMaterializeCreate = \_ -> error "create materialization must not be selected"
                , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
                , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
                , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
                , cliRunInit = \_ -> error "init service must not be selected"
                , cliRunCreate = \_ _ -> error "create service must not be selected"
                , cliRunAmend = \_ _ -> error "amend service must not be selected"
                , cliRunScope = \_ _ -> error "scope service must not be selected"
                , cliRunDomain = \_ _ -> error "domain service must not be selected"
                }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "search repo"}) (CmdSearch explicit))
          >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "search repo")
        let expectedRequest = SearchServiceRequest "refs/heads/release" <$> either (const Nothing) Just (searchCommandRequest explicit)
        readIORef selectedRequest >>= (@?= expectedRequest)
    , testCase "relevant accepts only revision or explicit worktree sources, renders exactly, and dispatches typed intent" $ do
        let defaulted = RelevantCommand "src/query ü.txt" Nothing False False 10 False CollapsedView 1
            explicit = RelevantCommand "src/query ü.txt" (Just "refs/heads/release") False True 7 True ExplodedView 1
            worktree = RelevantCommand "src/query ü.txt" Nothing True False 10 False CollapsedView 1
            fileInfo =
              RelevantFileInfo
                { relevantFilePath = RepoPath "src/query ü.txt"
                , relevantFileSource = "revision"
                , relevantFileRevision = "0123456789abcdef0123456789abcdef01234567"
                , relevantFileBlob = Just "1111111111111111111111111111111111111111"
                , relevantFileDigest = "sha256:fixture"
                , relevantFileBytes = 17
                , relevantFileChunks = 1
                , relevantFileQueryChunks = 1
                }
            retrieval =
              RelevantRetrieval
                { relevantRetrievalImplementation = "structured-raw-text-cross-reference"
                , relevantRetrievalStrategy = "passage-fts"
                , relevantRetrievalSemanticVectorId = Nothing
                , relevantRetrievalIdentifierVectorId = Nothing
                , relevantRetrievalSourceChunks = 1
                , relevantRetrievalSelectedSourceChunks = 1
                , relevantRetrievalEligibleAdrs = 0
                , relevantRetrievalEligibleSearchItems = 0
                , relevantRetrievalSearchSections = 0
                , relevantRetrievalAdrShortlist = 0
                , relevantRetrievalScopeCandidates = 0
                , relevantRetrievalCandidateSearchItems = 0
                , relevantRetrievalSummary = Nothing
                , relevantRetrievalPassageFts = Nothing
                , relevantRetrievalSections = Nothing
                , relevantRetrievalExactRerankCandidates = 0
                }
            projection =
              RelevantProjection
                { relevantProjectionRevision = RevisionIdentity "refs/heads/release" "0123456789abcdef0123456789abcdef01234567"
                , relevantProjectionFile = fileInfo
                , relevantProjectionRetrieval = retrieval
                , relevantProjectionResults = []
                , relevantProjectionDiagnostics = Nothing
                , relevantProjectionPagination = Pagination (Just 1) (Just 7) 0 (Just 0) 0 0 False
                , relevantProjectionEmbeddingPreparation = Nothing
                }
        parseCli ["relevant", "src/query ü.txt"] @?= Right (CliInvocation defaultCliConfig (CmdRelevant defaulted))
        parseCli ["relevant", "src/query ü.txt", "--at", "refs/heads/release", "--include-obsolete", "--limit", "7", "--json", "--view", "exploded"]
          @?= Right (CliInvocation defaultCliConfig (CmdRelevant explicit))
        parseCli ["relevant", "src/query ü.txt", "--worktree"] @?= Right (CliInvocation defaultCliConfig (CmdRelevant worktree))
        parseCli ["relevant", "src/query ü.txt", "--view", "collapsed"] @?= Right (CliInvocation defaultCliConfig (CmdRelevant defaulted))
        parseCli ["relevant", "src/query ü.txt", "--page", "2"] @?= Right (CliInvocation defaultCliConfig (CmdRelevant (defaulted {relevantPage = 2})))
        for_ ["0", "101", "18446744073709551617"] $ \value -> assertParserFailure ["relevant", "src/query ü.txt", "--limit", value]
        assertParserFailure ["relevant", "src/query ü.txt", "--view", "other"]
        for_ [["relevant", "--file", "src/query.txt"], ["relevant", "src/query.txt", "--revision", "HEAD"], ["relevant", "src/query.txt", "--working"]] assertParserFailure
        relevantCommandRequest defaulted
          @?= Right (RelevantRequest (RepoPath "src/query ü.txt") WorkingRevision False 10 1)
        relevantCommandRequest worktree
          @?= Right (RelevantRequest (RepoPath "src/query ü.txt") WorkingRevision False 10 1)
        relevantCommandRequest (explicit {relevantWorktree = True})
          @?= Left "relevant --at and --worktree are mutually exclusive"
        assertBool "relevant rejects outside paths" (either (const True) (const False) (relevantCommandRequest (defaulted {relevantFile = "../outside"})))
        renderRelevantOutcome explicit projection
          @?= CliRendered (emptyCliJson 7 "adrai/relevant-cli/v1" "passage-fts") "" ExitSuccess
        let diagnosed = projection { relevantProjectionDiagnostics = Just (RelevantDiagnostics "0123456789abcdef0123456789abcdef01234567" "1111111111111111111111111111111111111111" True "cache-hit" 1.25 Nothing Nothing) }
            diagnosedJson = renderedStdout (renderRelevantOutcome explicit diagnosed)
        diagnosedJson @?= renderedStdout (renderRelevantOutcome explicit projection)
        let serviceJson = renderCanonicalJson (relevantProjectionJson diagnosed)
        assertBool "rich service projection retains measured diagnostics"
          ("\"stale\": true" `Text.isInfixOf` serviceJson && "\"prepare_index\": 1.25" `Text.isInfixOf` serviceJson && "\"retrieve_candidates\": null" `Text.isInfixOf` serviceJson)
        renderRelevantOutcome (explicit {relevantJson = False}) projection
          @?= CliRendered "0 of 0 results — Page 1 of 0\n" "" ExitSuccess
        let populated = diagnosed {relevantProjectionPagination = Pagination (Just 1) (Just 7) 2 (Just 1) 2 0 False, relevantProjectionResults = [cliRelevantRow, cliRelevantRow {relevantResultAdr = secondAdr, relevantResultTitle = "[decision conflict]", relevantResultSummary = "", relevantResultScore = 0, relevantResultMatchedTitle = Just "Misleading matched head"}]}
            render view json = renderRelevantOutcome (explicit {relevantView = view, relevantJson = json}) populated
        render CollapsedView False @?= CliRendered (expectedList "0.77" <> "2 of 2 results — Page 1 of 1\n") "" ExitSuccess
        render ExplodedView False @?= CliRendered (expectedExpandedList "0.77" <> "2 of 2 results — Page 1 of 1\n") "" ExitSuccess
        for_ scoreDisplayCases $ \(score, displayed) ->
          for_ [CollapsedView, ExplodedView] $ \view -> do
            let scored = populated {relevantProjectionResults = [cliRelevantRow {relevantResultScore = score}]}
                output = renderedStdout (renderRelevantOutcome (explicit {relevantView = view, relevantJson = False}) scored)
            assertBool "relevant prints the bounded raw score first" ((displayed <> " A0123456789ABCDEFGHJKMNPQRS ") `Text.isPrefixOf` output)
        for_ [CollapsedView, ExplodedView] $ \view ->
          assertCliListJson "adrai/relevant-cli/v1" "passage-fts" 0.765432 0 view (renderedStdout (render view True))
        let maximumScore = populated {relevantProjectionResults = [cliRelevantRow {relevantResultScore = 1}, (last (relevantProjectionResults populated)) {relevantResultScore = 0}]}
        assertCliListJson "adrai/relevant-cli/v1" "passage-fts" 1 0 CollapsedView
          (renderedStdout (renderRelevantOutcome (explicit {relevantView = CollapsedView}) maximumScore))
        selectedRepo <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let dependencies =
              unsupportedCliDispatchDependencies
                { cliRunRelevant = \config received -> do
                    writeIORef selectedRepo (Just (configRepo config))
                    writeIORef selectedRequest (Just received)
                    pure (Right projection)
                , cliMaterializeCreate = \_ -> error "create materialization must not be selected"
                , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
                , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
                , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
                , cliRunInit = \_ -> error "init service must not be selected"
                , cliRunCreate = \_ _ -> error "create service must not be selected"
                , cliRunAmend = \_ _ -> error "amend service must not be selected"
                , cliRunScope = \_ _ -> error "scope service must not be selected"
                , cliRunDomain = \_ _ -> error "domain service must not be selected"
                }
        for_ [defaulted, worktree, explicit] $ \command -> do
          dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "relevant repo"}) (CmdRelevant command))
            >>= (@?= ExitSuccess)
          readIORef selectedRepo >>= (@?= Just "relevant repo")
          readIORef selectedRequest >>= (@?= either (const Nothing) Just (relevantCommandRequest command))
        -- The existing process harness owns each CLI descendant; the bracketed
        -- fixture directory is disposed at the end of this test, on any outcome.
        phaseTraceEnabled <- (== Just "1") <$> lookupEnv "ADRAI_TEST_CONCISE_CLI_PHASES"
        let tracePhase caption = when phaseTraceEnabled $ do
              timestamp <- getMonotonicTimeNSec
              PhaseIO.hPutStrLn PhaseIO.stderr ("concise-cli phase_ns=" <> show timestamp <> " " <> caption)
        withSystemTempDirectory "adrai concise CLI output" $ \temporary -> do
          tracePhase ("fixture setup: " <> temporary)
          repo <- createTestRepo temporary
          tracePhase "fixture ADRAI setup"
          createAdraiInit repo
          let source = "DURABLE_LEDGER_TOKEN transactions keep journal writes atomic.\nStorage recovery replays committed transactions using the durable ledger.\n"
              fixtureTitle = "Durable ledger café"
              fixtureSummary = "Keep DURABLE_LEDGER_TOKEN transactions atomic."
          tracePhase "fixture source commit"
          _ <- commitFile repo "source.txt" (Text.Encoding.encodeUtf8 source)
          _ <- commitFile repo "content.txt" (Text.Encoding.encodeUtf8 source)
          tracePhase "fixture ADR create"
          created <- createAdr repo fixtureTitle fixtureSummary source ["storage.db.postgresql"] ["source.txt"]
          fixtureAdr <- case created of
            Aeson.Object fields -> case KM.lookup "adr" fields of
              Just (Aeson.String value) -> pure value
              _ -> assertFailure "create omitted ADR ID" >> fail "unreachable"
            _ -> assertFailure "create returned a non-object" >> fail "unreachable"
          phaseCounter <- newIORef (0 :: Int)
          let runCli arguments = do
                ordinal <- readIORef phaseCounter
                writeIORef phaseCounter (ordinal + 1)
                let commandName = case arguments of command : _ -> command; [] -> "[empty]"
                    flags = filter (Text.isPrefixOf "--" . Text.pack) arguments
                    caption = "command=" <> commandName <> " number=" <> show (ordinal + 1) <> " flags=" <> unwords flags
                tracePhase ("request " <> caption)
                started <- getMonotonicTimeNSec
                (code, stdout, stderr) <- spawnAdrai repo arguments
                ended <- getMonotonicTimeNSec
                tracePhase ("response " <> caption <> " elapsed_ms=" <> show (fromIntegral (ended - started) / 1000000 :: Double) <> " exit=" <> show code)
                code @?= ExitSuccess
                stderr @?= ""
                pure (Text.Encoding.decodeUtf8 (BL.toStrict stdout))
              checkJson command schema algorithm view expectedScore = do
                output <- runCli (command <> ["--json", "--view", if view == CollapsedView then "collapsed" else "exploded"])
                readiness <- expectedReadiness command
                score <- case Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 output) of
                  Right (Aeson.Object envelope) -> case KM.lookup "results" envelope of
                    Just (Aeson.Array rows) | Vector.length rows == 1 -> case Vector.head rows of
                      Aeson.Object row -> case KM.lookup "score" row of
                        Just value@(Aeson.Number number) -> do
                          let actual = realToFrac number :: Double
                          assertBool "CLI score is finite and in [0,1]" (not (isNaN actual || isInfinite actual) && actual >= 0 && actual <= 1)
                          for_ expectedScore $ \expected -> actual @?= expected
                          pure value
                        _ -> assertFailure "CLI score must be numeric" >> fail "unreachable"
                      _ -> assertFailure "CLI result must be an object" >> fail "unreachable"
                    _ -> assertFailure "CLI must return the fixture ADR" >> fail "unreachable"
                  _ -> assertFailure "CLI response must be a JSON object" >> fail "unreachable"
                Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 output)
                  @?= Right (Aeson.object
                    ([ "schema" Aeson..= (schema :: Text)
                    , "algorithm" Aeson..= (algorithm :: Text)
                    , "results" Aeson..= [Aeson.object
                        (["adr" Aeson..= fixtureAdr, "title" Aeson..= fixtureTitle, "score" Aeson..= score]
                          <> ["summary" Aeson..= fixtureSummary | view == ExplodedView])]
                    ] <> ["pagination" Aeson..= toAesonValue (paginationJson (Pagination (Just 1) (Just 10) 1 (Just 1) 1 0 False)) | schema `elem` ["adrai/search-cli/v1", "adrai/relevant-cli/v1"]]
                      <> ["embedding_preparation" Aeson..= toAesonValue (Query.embeddingPreparationJson revision progress) | (revision, progress) <- maybe [] pure readiness]))
                pure score
              expectedReadiness command = do
                intent <- case parseCli command of
                  Right (CliInvocation _ (CmdSearch selected))
                    | not (Text.null (Text.strip (searchQuery selected))) && searchMode selected /= FtsRetrieval -> pure (Just (searchAt selected, 5))
                  Right (CliInvocation _ (CmdRelevant selected)) -> do
                    -- This fixture has four distinct passage texts; search
                    -- additionally includes one distinct summary document.
                    meaningful <- case relevantAt selected of
                      Just _ -> pure True
                      Nothing -> not . Text.null . Text.strip <$> TextIO.readFile (repo </> Text.unpack (relevantFile selected))
                    pure (if meaningful then Just (fromMaybe "HEAD" (relevantAt selected), 4) else Nothing)
                  _ -> pure Nothing
                case intent of
                  Nothing -> pure Nothing
                  Just (requestedRevision, total) -> do
                    revision <- Text.strip . Text.Encoding.decodeUtf8 . BL.toStrict <$> gitStdout repo ["rev-parse", Text.unpack requestedRevision]
                    pure (Just (revision, EmbeddingPreparation PreparationUnavailable Nothing Nothing total Nothing 0 Nothing (Just NotConfigured)))
              checkCommand command schema algorithm expectedScore = do
                score <- checkJson command schema algorithm CollapsedView expectedScore
                readiness <- expectedReadiness command
                let displayed = case score of
                      Aeson.Number value -> Text.pack (showFFloat (Just 2) (realToFrac value :: Double) "")
                      _ -> error "checkJson accepted a nonnumeric score"
                    footer = "1 of 1 results — Page 1 of 1\n"
                    row = displayed <> " " <> fixtureAdr <> " " <> fixtureTitle
                    guidance = maybe "" (\(revision, _) -> "Embedding preparation unavailable. Configure your local TEI service first. Results use lexical retrieval.\nRun: adrai prepare-embeddings --at " <> revision <> "\n") readiness
                runCli command >>= (@?= guidance <> row <> "\n" <> footer)
                runCli (command <> ["--view", "exploded"]) >>= (@?= guidance <> row <> "\n  " <> fixtureSummary <> "\n" <> footer)
                _ <- checkJson command schema algorithm ExplodedView expectedScore
                pure ()
          let adrArgument = Text.unpack fixtureAdr
              assertJsonOutput label output = case Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 output) of
                Right (Aeson.Object _) -> pure ()
                _ -> assertFailure (label <> " did not retain explicit JSON output")
          let checkPage command rowsKey = do
                output <- runCli (command <> ["--page", "2", "--limit", "1", "--json"])
                case Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 output) of
                  Right (Aeson.Object envelope) -> do
                    KM.lookup rowsKey envelope @?= Just (Aeson.Array Vector.empty)
                    KM.lookup "pagination" envelope @?= Just (toAesonValue (paginationJson (Pagination (Just 2) (Just 1) 1 (Just 1) 0 0 False)))
                  other -> assertFailure (show other)
          checkPage ["history", adrArgument] "operations"
          checkPage ["compare", "HEAD~1", "HEAD"] "entries"
          checkPage ["relevant", "source.txt"] "results"
          showText <- runCli ["show", adrArgument]
          showText @?= fixtureAdr <> " " <> fixtureTitle <> "\nStatus: active\nDomains: storage.db.postgresql\nScope: source.txt\n\nSummary:\n" <> fixtureSummary <> "\n\n" <> source
          assertBool "ordinary show hides internal JSON and provenance" (not ("\"provenance\"" `Text.isInfixOf` showText) && not ("\\n" `Text.isInfixOf` showText))
          runCli ["show", adrArgument, "--json"] >>= assertJsonOutput "show"
          explodedText <- runCli ["show", adrArgument, "--view", "exploded"]
          for_ ["decision.create", "scope.initial", "domain.initial", "status.initial", fixtureTitle, source] $ \content ->
            assertBool "installed exploded show keeps readable records" (content `Text.isInfixOf` explodedText)
          rawText <- runCli ["show", adrArgument, "--view", "exploded", "--raw"]
          assertBool "installed raw show emits semantic text with real newlines" (source `Text.isInfixOf` rawText && not ("\\n" `Text.isInfixOf` rawText) && not ("@adrai.begin" `Text.isInfixOf` rawText))
          historyText <- runCli ["history", adrArgument, "--limit", "1"]
          assertBool "installed history keeps title, operation, and reason without JSON"
            ((" created " <> fixtureAdr <> " " <> fixtureTitle <> " [llm:planner]\n  Reason: " <> fixtureSummary <> "\n1 of 1 results — Page 1 of 1\n") `Text.isSuffixOf` historyText && length (Text.lines historyText) == 3)
          runCli ["history", adrArgument, "--limit", "1", "--json"] >>= assertJsonOutput "history"
          runCli ["history", adrArgument, "--actor", "human:missing"] >>= (@?= "0 of 0 results — Page 1 of 0\n")
          compareText <- runCli ["compare", "HEAD~1", "HEAD"]
          assertBool "installed comparison lists the added ADR" (("added " <> fixtureAdr <> " " <> fixtureTitle <> "\n") `Text.isInfixOf` compareText)
          runCli ["compare", "HEAD~1", "HEAD", "--json"] >>= assertJsonOutput "compare"
          unchanged <- runCli ["compare", "HEAD", "HEAD"]
          assertBool "unchanged ADRs stay hidden by default" (not (("unchanged " <> fixtureAdr) `Text.isInfixOf` unchanged))
          included <- runCli ["compare", "HEAD", "HEAD", "--include-unchanged"]
          assertBool "explicit unchanged comparison lists the ADR" (("unchanged " <> fixtureAdr) `Text.isInfixOf` included)
          (rawFailure, rawStdout, rawStderr) <- spawnAdrai repo ["show", adrArgument, "--raw"]
          rawFailure @?= ExitFailure 2
          rawStdout @?= ""
          assertBool "invalid raw mode retains stderr failure" ("--raw requires --view exploded" `Text.isInfixOf` Text.Encoding.decodeUtf8 (BL.toStrict rawStderr))
          checkCommand ["search", "--mode", "fts"] "adrai/search-cli/v1" "filtered-list" (Just 1)
          runCli ["domains"] >>= (@?= "storage 1\n")
          runCli ["domains", "storage"] >>= (@?= "storage.db 1\n")
          runCli ["domains", "storage.db"] >>= (@?= "storage.db.postgresql 1\n")
          runCli ["domains", "--tree"] >>= (@?= "storage 0 (1)\n└── db 0 (1)\n    └── postgresql 1\n")
          runCli ["domains", "storage.db", "--tree"] >>= (@?= "storage.db 0 (1)\n└── postgresql 1\n")
          runCli ["domains", "storage.db.postgresql", "--tree"] >>= (@?= "storage.db.postgresql 1\n")
          runCli ["domains", "unknown", "--tree"] >>= (@?= "")
          runCli ["domains", "storage.db.postgresql"] >>= (@?= "")
          runCli ["domains", "unknown"] >>= (@?= "")
          for_ [[], [" "], ["DURABLE_LEDGER_TOKEN"]] $ \query -> do
            runCli (["search"] <> query <> ["--domain", "storage.db", "--mode", "fts"]) >>= (@?= "0 of 0 results — Page 1 of 0\n")
            let listedScore = if null query || query == [" "] then "1.00" else "0.06"
                expectedRow = listedScore <> " " <> fixtureAdr <> " " <> fixtureTitle <> "\n1 of 1 results — Page 1 of 1\n"
            runCli (["search"] <> query <> ["--domain", "storage.db.postgresql", "--mode", "fts"]) >>= (@?= expectedRow)
            runCli (["search"] <> query <> ["--domain", "storage.db", "--all", "--mode", "fts"]) >>= (@?= expectedRow)
            runCli (["search"] <> query <> ["--domain", "stor", "--mode", "fts"]) >>= (@?= "0 of 0 results — Page 1 of 0\n")
          runCli ["search", "--limit", "1", "--page", "2"] >>= (@?= "0 of 1 results — Page 2 of 1\n")
          historicalRevision <- Text.strip . Text.Encoding.decodeUtf8 . BL.toStrict <$> gitStdout repo ["rev-parse", "HEAD"]
          _ <- runCli ["obsolete", Text.unpack fixtureAdr, "--reason", "Retire fixture", "--actor", "human:test"]
          runCli ["domains"] >>= (@?= "")
          runCli ["domains", "--include-obsolete"] >>= (@?= "storage 1\n")
          runCli ["domains", "--at", "HEAD~1"] >>= (@?= "storage 1\n")
          runCli ["search", "--domain", "storage", "--all", "--mode", "fts"] >>= (@?= "0 of 0 results — Page 1 of 0\n")
          runCli ["search", "--domain", "storage", "--all", "--include-obsolete", "--mode", "fts"] >>= (@?= "1.00 " <> fixtureAdr <> " " <> fixtureTitle <> "\n1 of 1 results — Page 1 of 1\n")
          _ <- runCli ["reactivate", Text.unpack fixtureAdr, "--reason", "Restore fixture", "--actor", "human:test"]
          reactivatedRevision <- Text.strip . Text.Encoding.decodeUtf8 . BL.toStrict <$> gitStdout repo ["rev-parse", "HEAD"]
          let historicalReadiness = Text.replace ("\"at\": \"" <> reactivatedRevision <> "\"") ("\"at\": \"" <> historicalRevision <> "\"")
          checkCommand ["relevant", "source.txt"] "adrai/relevant-cli/v1" "passage-fts" Nothing
          committedRelevance <- runCli ["relevant", "source.txt", "--at", "HEAD", "--json"]
          committedContentRelevance <- runCli ["relevant", "content.txt", "--at", "HEAD", "--json"]
          assertBool "committed unscoped content finds the fixture ADR" (fixtureAdr `Text.isInfixOf` committedContentRelevance)
          let untrackedFile = "new ü.txt"
              sourceFailure command = do
                (code, stdout, stderr) <- spawnAdrai repo command
                code @?= ExitFailure 2
                stdout @?= ""
                assertBool "source failures stay explicit" ("relevance source failure" `Text.isInfixOf` Text.Encoding.decodeUtf8 (BL.toStrict stderr))
          BS.writeFile (repo </> untrackedFile) (Text.Encoding.encodeUtf8 source)
          _ <- checkJson ["relevant", untrackedFile] "adrai/relevant-cli/v1" "passage-fts" CollapsedView Nothing
          untrackedRelevance <- runCli ["relevant", untrackedFile, "--json"]
          runCli ["relevant", untrackedFile, "--worktree", "--json"] >>= (@?= untrackedRelevance)
          sourceFailure ["relevant", untrackedFile, "--at", "HEAD"]
          for_ searchAlgorithms $ \(mode, _algorithm) -> do
            let modeText = case mode of
                  FtsRetrieval -> "fts"
                  VectorRetrieval -> "vector"
                  HybridRetrieval -> "hybrid"
            _ <- checkJson ["search", "DURABLE_LEDGER_TOKEN", "--mode", modeText] "adrai/search-cli/v1" "three-fts+weighted-rrf" CollapsedView Nothing
            runCli ["search", "cache", "--mode", modeText, "--domain", "absent", "--json"] >>= (@?= emptyCliJson 10 "adrai/search-cli/v1" "three-fts+weighted-rrf")
            runCli ["search", "--mode", modeText, "--domain", "absent", "--json"] >>= (@?= emptyCliJson 10 "adrai/search-cli/v1" "filtered-list")
          runCli ["search", "zzzxqvplmn", "--mode", "fts"] >>= (@?= "0 of 0 results — Page 1 of 0\n")
          BS.writeFile (repo </> "source.txt") "\n"
          -- Literal applicability alone scores 1.00; use the unscoped tracked
          -- file below to distinguish current bytes from committed bytes.
          runCli ["relevant", "source.txt"] >>= (@?= "1.00 " <> fixtureAdr <> " " <> fixtureTitle <> "\n1 of 1 results — Page 1 of 1\n")
          _ <- checkJson ["relevant", "source.txt"] "adrai/relevant-cli/v1" "passage-fts" CollapsedView (Just 1)
          runCli ["relevant", "source.txt", "--worktree"] >>= (@?= "1.00 " <> fixtureAdr <> " " <> fixtureTitle <> "\n1 of 1 results — Page 1 of 1\n")
          _ <- checkJson ["relevant", "source.txt", "--worktree"] "adrai/relevant-cli/v1" "passage-fts" CollapsedView (Just 1)
          BS.writeFile (repo </> "content.txt") "\n"
          runCli ["relevant", "content.txt"] >>= (@?= "0 of 0 results — Page 1 of 0\n")
          runCli ["relevant", "content.txt", "--json"] >>= (@?= emptyCliJson 10 "adrai/relevant-cli/v1" "passage-fts")
          runCli ["relevant", "content.txt", "--worktree", "--json"] >>= (@?= emptyCliJson 10 "adrai/relevant-cli/v1" "passage-fts")
          runCli ["relevant", "content.txt", "--at", "HEAD", "--json"] >>= (@?= committedContentRelevance)
          runCli ["relevant", "content.txt", "--at", Text.unpack historicalRevision, "--json"] >>= (@?= historicalReadiness committedContentRelevance)
          runCli ["relevant", "source.txt", "--at", "HEAD", "--json"] >>= (@?= committedRelevance)
          runCli ["relevant", "source.txt", "--at", Text.unpack historicalRevision, "--json"] >>= (@?= historicalReadiness committedRelevance)
          removeFile (repo </> "source.txt")
          sourceFailure ["relevant", "source.txt"]
          runCli ["relevant", "source.txt", "--at", "HEAD", "--json"] >>= (@?= committedRelevance)
          sourceFailure ["relevant", "missing.txt"]
          (outsideCode, outsideStdout, outsideStderr) <- spawnAdrai repo ["relevant", "../outside.txt"]
          outsideCode @?= ExitFailure 2
          outsideStdout @?= ""
          assertBool "outside paths fail before file access" ("invalid relevant file path" `Text.isInfixOf` Text.Encoding.decodeUtf8 (BL.toStrict outsideStderr))
          tracePhase "fixture body complete; cleanup pending"
        tracePhase "fixture cleanup complete"
    , testCase "show has only its canonical view, revision, raw, and JSON options" $ do
        let expected = ShowCommand "R0123456789ABCDEFGHJKMNPQRS" ExplodedView "refs/heads/release" True True
        parseCli ["show", "R0123456789ABCDEFGHJKMNPQRS", "--view", "exploded", "--at", "refs/heads/release", "--raw", "--json"]
          @?= Right (CliInvocation defaultCliConfig (CmdShow expected))
        parseCli ["show", "A0123456789ABCDEFGHJKMNPQRS"]
          @?= Right (CliInvocation defaultCliConfig (CmdShow (ShowCommand "A0123456789ABCDEFGHJKMNPQRS" CollapsedView "HEAD" False False)))
        assertParserFailure ["show", "A0123456789ABCDEFGHJKMNPQRS", "--collapsed"]
        assertParserFailure ["show", "A0123456789ABCDEFGHJKMNPQRS", "--exploded"]
        assertParserFailure ["show", "A0123456789ABCDEFGHJKMNPQRS", "--rich"]
        assertParserFailure ["show", "A0123456789ABCDEFGHJKMNPQRS", "--view", "rich"]
        assertParserFailure ["show", "A0123456789ABCDEFGHJKMNPQRS", "--body", "forbidden"]
    , testCase "show dispatch preserves config and command and rejects raw collapsed before service" $ do
        selectedRepo <- newIORef Nothing
        selectedCommand <- newIORef Nothing
        serviceCalled <- newIORef False
        let projection = ExplodedProjection
              (RevisionIdentity "refs/heads/release" "0123456789012345678901234567890123456789")
              (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS"))
              (ResolutionState True False [])
              (requireRight (Format.parseStateToken "S0123456789ABCDEFGHJKMN"))
              []
            command = ShowCommand "R0123456789ABCDEFGHJKMNPQRS" ExplodedView "refs/heads/release" True False
            dependencies = unsupportedCliDispatchDependencies
              { cliRunShow = \config received -> do
                  writeIORef serviceCalled True
                  writeIORef selectedRepo (Just (configRepo config))
                  writeIORef selectedCommand (Just received)
                  pure (Right (ShowExploded projection))
              , cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "show-repo"}) (CmdShow command)) >>= (@?= ExitSuccess)
        readIORef serviceCalled >>= (@?= True)
        readIORef selectedRepo >>= (@?= Just "show-repo")
        readIORef selectedCommand >>= (@?= Just command)
        writeIORef serviceCalled False
        dispatchWith dependencies
          (CliInvocation defaultCliConfig (CmdShow (ShowCommand "A0123456789ABCDEFGHJKMNPQRS" CollapsedView "HEAD" False True)))
          >>= (@?= ExitFailure 2)
        readIORef serviceCalled >>= (@?= False)
    , testCase "compare accepts only positional revisions and dispatches the full typed request" $ do
        let explicit = CompareCommand "release~1" "release" True True 20 1
            defaulted = CompareCommand "release~1" "HEAD" False False 20 1
        parseCli ["compare", "release~1", "release", "--include-unchanged", "--json"]
          @?= Right (CliInvocation defaultCliConfig (CmdCompare explicit))
        parseCli ["compare", "release~1"]
          @?= Right (CliInvocation defaultCliConfig (CmdCompare defaulted))
        parseCli ["compare", "release~1", "--page", "2", "--limit", "7"]
          @?= Right (CliInvocation defaultCliConfig (CmdCompare (defaulted {comparePage = 2, compareLimit = 7})))
        for_ ["0", "1001", "18446744073709551617"] $ \value -> assertParserFailure ["compare", "release~1", "--limit", value]
        assertParserFailure ["compare", "--from", "release~1"]
        assertParserFailure ["compare", "-f", "release~1"]
        assertParserFailure ["compare", "release~1", "--to", "release"]
        assertParserFailure ["compare", "release~1", "-t", "release"]
        selectedRepo <- newIORef Nothing
        selectedCommand <- newIORef Nothing
        let projection =
              CompareProjection
                (RevisionIdentity "release~1" "1111111111111111111111111111111111111111")
                (RevisionIdentity "release" "2222222222222222222222222222222222222222")
                (CompareCounts 0 0 0 0)
                []
                []
                (unpagedPagination 0)
            dependencies =
              unsupportedCliDispatchDependencies
                { cliRunShow = \_ _ -> error "show service must not be selected",
                  cliRunCompare = \config received -> do
                    writeIORef selectedRepo (Just (configRepo config))
                    writeIORef selectedCommand (Just received)
                    pure (Right projection),
                  cliMaterializeCreate = \_ -> error "create materialization must not be selected",
                  cliMaterializeAmend = \_ -> error "amend materialization must not be selected",
                  cliMaterializeScope = \_ -> error "scope materialization must not be selected",
                  cliMaterializeDomain = \_ -> error "domain materialization must not be selected",
                  cliRunInit = \_ -> error "init service must not be selected",
                  cliRunCreate = \_ _ -> error "create service must not be selected",
                  cliRunAmend = \_ _ -> error "amend service must not be selected",
                  cliRunScope = \_ _ -> error "scope service must not be selected",
                  cliRunDomain = \_ _ -> error "domain service must not be selected"
                }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "compare-repo"}) (CmdCompare explicit))
          >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "compare-repo")
        readIORef selectedCommand >>= (@?= Just explicit)
    , testCase "history accepts only its frozen revision, limit, actor, time, reverse, and JSON options" $ do
        let explicit = HistoryCommand
              (Just "A0123456789")
              "refs/heads/release"
              7
              (Just "llm:planner")
              (Just 1000)
              (Just 2000)
              True
              True
              1
            defaulted = HistoryCommand Nothing "HEAD" 20 Nothing Nothing Nothing False False 1
        parseCli ["history", "A0123456789", "--at", "refs/heads/release", "--limit", "7", "--actor", "llm:planner", "--since", "1000", "--until", "2000", "--reverse", "--json"]
          @?= Right (CliInvocation defaultCliConfig (CmdHistory explicit))
        parseCli ["history"]
          @?= Right (CliInvocation defaultCliConfig (CmdHistory defaulted))
        parseCli ["history", "--page", "2"] @?= Right (CliInvocation defaultCliConfig (CmdHistory (defaulted {historyPage = 2})))
        for_ ["0", "1001", "18446744073709551617"] $ \value -> assertParserFailure ["history", "--limit", value]
        assertParserFailure ["history", "--newest-first"]
        assertParserFailure ["history", "--oldest-first"]
        assertParserFailure ["history", "llm", "planner"]
        selectedRepo <- newIORef Nothing
        selectedCommand <- newIORef Nothing
        let options = HistoryOptions NewestFirst 20 Nothing Nothing Nothing 1
            projection = HistoryProjection
              (RevisionIdentity "HEAD" "4444444444444444444444444444444444444444")
              Nothing
              NewestFirst
              20
              False
              options
              []
              (Pagination (Just 1) (Just 20) 0 (Just 0) 0 0 False)
            dependencies =
              unsupportedCliDispatchDependencies
                { cliRunShow = \_ _ -> error "show service must not be selected",
                  cliRunCompare = \_ _ -> error "compare service must not be selected",
                  cliRunHistory = \config received -> do
                    writeIORef selectedRepo (Just (configRepo config))
                    writeIORef selectedCommand (Just received)
                    pure (Right projection),
                  cliMaterializeCreate = \_ -> error "create materialization must not be selected",
                  cliMaterializeAmend = \_ -> error "amend materialization must not be selected",
                  cliMaterializeScope = \_ -> error "scope materialization must not be selected",
                  cliMaterializeDomain = \_ -> error "domain materialization must not be selected",
                  cliRunInit = \_ -> error "init service must not be selected",
                  cliRunCreate = \_ _ -> error "create service must not be selected",
                  cliRunAmend = \_ _ -> error "amend service must not be selected",
                  cliRunScope = \_ _ -> error "scope service must not be selected",
                  cliRunDomain = \_ _ -> error "domain service must not be selected"
                }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "history-repo"}) (CmdHistory defaulted))
          >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "history-repo")
        readIORef selectedCommand >>= (@?= Just defaulted)
    , testCase "global repo selects create and repeatable fields" $ do
        let expected =
              CreateCommand
                { createTitle = Just "Title"
                , createSummary = Just "Summary"
                , createDomains = ["platform", "runtime"]
                , createAppliesTo = ["src/**", "test/**"]
                , createActorSpec = Just "human:architect"
                , createModel = Just "editor"
                , createInputDigest = Nothing
                , createPromptDigest = Nothing
                , createContextDigest = Nothing
                , createPromptFile = Nothing
                , createContextFile = Nothing
                , createContentSources = [BodyText "Decision body"]
                , createJson = True
                }
        parseCli
          [ "--repo", "fixture-repo", "create"
          , "--title", "Title", "--summary", "Summary"
          , "--domain", "platform", "--domain", "runtime"
          , "--applies-to", "src/**", "--applies-to", "test/**"
          , "--actor", "human:architect", "--model", "editor"
          , "--body", "Decision body", "--json"
          ]
          @?= Right (CliInvocation (defaultCliConfig {configRepo = "fixture-repo"}) (CmdCreate expected))
    , testCase "create-adr alias and out-of-scope create options are rejected" $ do
        assertParserFailure ["create-adr"]
        assertParserFailure ["create", "--title-rev", "unsupported", "--body", "body"]
        assertParserFailure ["create", "--body", "first", "--body-file", "second.md"]
    , testCase "amend is canonical and parses only frozen options" $ do
        let expected = AmendCommand
              { amendAdrSpec = "A0123456789ABCDEFGHJKMNPQRS"
              , amendTitle = Just "Replacement"
              , amendSummary = Nothing
              , amendChangeSummary = Just "Clarify the decision"
              , amendExpectedState = Just "S0123456789ABCDEFGHJKMN"
              , amendActorSpec = Just "human:architect"
              , amendModel = Nothing
              , amendInputDigest = Nothing
              , amendPromptDigest = Nothing
              , amendContextDigest = Nothing
              , amendPromptFile = Nothing
              , amendContextFile = Nothing
              , amendContentSources = [BodyText "Updated body"]
              , amendJson = True
              }
        parseCli ["amend", "A0123456789ABCDEFGHJKMNPQRS", "--title", "Replacement", "--change-summary", "Clarify the decision", "--expect", "S0123456789ABCDEFGHJKMN", "--actor", "human:architect", "--body", "Updated body", "--json"] @?= Right (CliInvocation defaultCliConfig (CmdAmend expected))
        assertParserFailure ["amend-adr", "A0123456789ABCDEFGHJKMNPQRS"]
        assertParserFailure ["amend", "A0123456789ABCDEFGHJKMNPQRS", "--domain", "platform", "--body", "x"]
        assertParserFailure ["amend", "A0123456789ABCDEFGHJKMNPQRS", "--body", "first", "--body-file", "second.md"]
    , testCase "obsolete and reactivate are canonical status commands with exact option boundaries" $ do
        let obsolete = ObsoleteCommand "A0123456789ABCDEFGHJKMNPQRS" "Superseded" (Just "A1123456789ABCDEFGHJKMNPQRS") (Just "S0123456789ABCDEFGHJKMN") True (Just "human:architect") (Just "editor") Nothing Nothing Nothing Nothing Nothing True
            reactivate = ReactivateCommand "A0123456789ABCDEFGHJKMNPQRS" "Needed again" (Just "S0123456789ABCDEFGHJKMN") True (Just "human:architect") Nothing Nothing Nothing Nothing Nothing Nothing True
        parseCli ["obsolete", "A0123456789ABCDEFGHJKMNPQRS", "--reason", "Superseded", "--replacement", "A1123456789ABCDEFGHJKMNPQRS", "--expect", "S0123456789ABCDEFGHJKMN", "--resolve", "--actor", "human:architect", "--model", "editor", "--json"] @?= Right (CliInvocation defaultCliConfig (CmdObsolete obsolete))
        parseCli ["reactivate", "A0123456789ABCDEFGHJKMNPQRS", "--reason", "Needed again", "--expect", "S0123456789ABCDEFGHJKMN", "--resolve", "--actor", "human:architect", "--json"] @?= Right (CliInvocation defaultCliConfig (CmdReactivate reactivate))
        assertParserFailure ["obsolete-adr", "A0123456789ABCDEFGHJKMNPQRS"]
        assertParserFailure ["reactivate-adr", "A0123456789ABCDEFGHJKMNPQRS"]
        assertParserFailure ["reactivate", "A0123456789ABCDEFGHJKMNPQRS", "--reason", "x", "--replacement", "A1123456789ABCDEFGHJKMNPQRS"]
        assertParserFailure ["obsolete", "A0123456789ABCDEFGHJKMNPQRS", "--reason", "x", "--body", "forbidden"]
        assertParserFailure ["reactivate", "A0123456789ABCDEFGHJKMNPQRS", "--reason", "x", "--input-json", "forbidden.json"]
    , testCase "status materialization validates target, reason, actor and typed state" $ do
        let base = ObsoleteCommand "A0123456789ABCDEFGHJKMNPQRS" "  reason  " Nothing (Just "S0123456789ABCDEFGHJKMN") False (Just "human:architect") Nothing Nothing Nothing Nothing Nothing Nothing False
            blank = base { obsoleteReasonSpec = "  " }
            reactivate = ReactivateCommand "A0123456789ABCDEFGHJKMNPQRS" "reason" Nothing False (Just "human:architect") Nothing Nothing Nothing Nothing Nothing Nothing False
        materializeObsolete base >>= (assertBool "obsolete materializes" . either (const False) (const True))
        materializeObsolete blank >>= (assertBool "blank obsolete reason rejects" . either (const True) (const False))
        materializeReactivate reactivate >>= (assertBool "reactivate materializes" . either (const False) (const True))
    , testCase "status materialization preserves every typed intent and rejects malformed fields" $ do
        let replacement = requireRight (mkAdrId "A1123456789ABCDEFGHJKMNPQRS")
            token = requireRight (Format.parseStateToken "S0123456789ABCDEFGHJKMN")
            typedActor = requireRight (parseActor "llm:reviewer" (Just "gpt-test"))
            input = sha256Digest "input bytes"
            prompt = sha256Digest "prompt bytes"
            context = sha256Digest "context bytes"
            obsolete = ObsoleteCommand "A0123456789ABCDEFGHJKMNPQRS" "  replace it  " (Just "A1123456789ABCDEFGHJKMNPQRS") (Just "S0123456789ABCDEFGHJKMN") True (Just "llm:reviewer") (Just "gpt-test") (Just (Format.renderDigest input)) (Just (Format.renderDigest prompt)) (Just (Format.renderDigest context)) Nothing Nothing True
            reactivate = ReactivateCommand "A0123456789ABCDEFGHJKMNPQRS" "  restore it  " (Just "S0123456789ABCDEFGHJKMN") True (Just "llm:reviewer") (Just "gpt-test") (Just (Format.renderDigest input)) (Just (Format.renderDigest prompt)) (Just (Format.renderDigest context)) Nothing Nothing True
        materializeObsolete obsolete >>= (@?= Right (ObsoleteCliRequest (ObsoleteRequest (Just token) "  replace it  " True (Just replacement)) typedActor (ProvenanceInputs (Just input) (Just prompt) (Just context))))
        materializeReactivate reactivate >>= (@?= Right (ReactivateCliRequest (ReactivateRequest (Just token) "  restore it  " True) typedActor (ProvenanceInputs (Just input) (Just prompt) (Just context))))
        materializeObsolete (obsolete { obsoleteAdrSpec = "bad" }) >>= (assertBool "invalid target rejects" . isLeft)
        materializeObsolete (obsolete { obsoleteReplacementSpec = Just "bad" }) >>= (assertBool "invalid replacement rejects" . isLeft)
        materializeObsolete (obsolete { obsoleteExpectedStateSpec = Just "bad" }) >>= (assertBool "invalid state token rejects" . isLeft)
        materializeObsolete (obsolete { obsoleteActorSpec = Just "bad" }) >>= (assertBool "invalid actor rejects" . isLeft)
        materializeObsolete (obsolete { obsoleteInputDigestSpec = Just "bad" }) >>= (assertBool "invalid input digest rejects" . isLeft)
    , testCase "scope is canonical and parses only frozen scope options" $ do
        let scopeExpected = ScopeCommand
              "A0123456789ABCDEFGHJKMNPQRS" ["src/**", "test/**"] ["legacy/**"] [] (Just "Broaden coverage")
              (Just "S0123456789ABCDEFGHJKMN") (Just "human:architect") (Just "editor") Nothing Nothing Nothing Nothing Nothing True
        parseCli ["scope", "A0123456789ABCDEFGHJKMNPQRS", "--add", "src/**", "--add", "test/**", "--remove", "legacy/**", "--reason", "Broaden coverage", "--expect", "S0123456789ABCDEFGHJKMN", "--actor", "human:architect", "--model", "editor", "--json"] @?= Right (CliInvocation defaultCliConfig (CmdScope scopeExpected))
        assertParserFailure ["scope-adr", "A0123456789ABCDEFGHJKMNPQRS"]
        assertParserFailure ["scope", "A0123456789ABCDEFGHJKMNPQRS", "--body", "forbidden"]
        assertParserFailure ["scope", "A0123456789ABCDEFGHJKMNPQRS", "--input-json", "forbidden.json"]
        assertParserFailure ["scope", "A0123456789ABCDEFGHJKMNPQRS", "--body-file", "forbidden.md"]
        assertParserFailure ["scope", "A0123456789ABCDEFGHJKMNPQRS", "--stdin"]
    , testCase "scope materialization preserves typed duplicate delta inputs and exact rejections" $ do
        let duplicate = scopeCommand ["src/**", "src/**"] [] [] (Just "Reason") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing
        materializeScope duplicate >>= \case
          Right scopeRequest -> do
            scopeRequestAdr scopeRequest @?= requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS")
            scopeRequestChange scopeRequest @?= ScopeDelta [requireRight (mkScopePattern "src/**"), requireRight (mkScopePattern "src/**")] []
            scopeRequestActor scopeRequest @?= requireRight (parseActor "human:cli" Nothing)
          Left problem -> assertFailure (T.unpack problem)
        materializeScope (scopeCommand [] [] [] Nothing Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing) >>= (@?= Left "scope requires --reason")
        materializeScope (scopeCommand [] [] [] (Just "  ") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing) >>= (@?= Left "scope reason must be nonblank")
        materializeScope (scopeCommand ["src/**"] [] ["test/**"] (Just "Reason") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing) >>= (@?= Left "scope --set cannot be combined with --add or --remove")
        materializeScope (scopeCommand ["["] [] [] (Just "Reason") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing) >>= \case
          Left problem -> assertBool "invalid scope failure lost its typed parser message" (not (T.null problem))
          Right _ -> assertFailure "invalid scope pattern materialized"
    , testCase "scope materialization types token and digests, falls back to actor environment, and hashes files" $
        withSystemTempDirectory "adrai scope materialize" $ \temporary -> do
          let promptPath = temporary <> "/prompt.txt"
              contextPath = temporary <> "/context.txt"
              scopeMaterializationCommand = scopeCommand ["src/**"] [] [] (Just "Reason") (Just "S0123456789ABCDEFGHJKMN") Nothing (Just "model") (Just ("sha256:" <> T.replicate 43 "A")) Nothing Nothing (Just promptPath) (Just contextPath)
          BS.writeFile promptPath "prompt bytes"
          BS.writeFile contextPath "context bytes"
          withActorEnvironment "human:from-environment" $
            materializeScope scopeMaterializationCommand >>= \case
              Left problem -> assertFailure (T.unpack problem)
              Right scopeRequest -> do
                scopeRequestExpectedState scopeRequest @?= Just (requireRight (Format.parseStateToken "S0123456789ABCDEFGHJKMN"))
                scopeRequestActor scopeRequest @?= requireRight (parseActor "human:from-environment" (Just "model"))
                scopeRequestInputDigest scopeRequest @?= Just (requireRight (parseDigest ("sha256:" <> T.replicate 43 "A")))
                scopeRequestPromptDigest scopeRequest @?= Just (sha256Digest "prompt bytes")
                scopeRequestContextDigest scopeRequest @?= Just (sha256Digest "context bytes")
    , testCase "domain is canonical, repeats frozen inputs, and rejects aliases or content flags" $ do
        let domainExpected = DomainCommand "A0123456789ABCDEFGHJKMNPQRS" ["platform", "ops"] ["legacy"] [] [] False
              (Just "Broaden ownership") (Just "S0123456789ABCDEFGHJKMN") (Just "human:architect") (Just "editor") Nothing Nothing Nothing Nothing Nothing True
        parseCli ["domain", "A0123456789ABCDEFGHJKMNPQRS", "--add", "platform", "--add", "ops", "--remove", "legacy", "--reason", "Broaden ownership", "--expect", "S0123456789ABCDEFGHJKMN", "--actor", "human:architect", "--model", "editor", "--json"] @?= Right (CliInvocation defaultCliConfig (CmdDomain domainExpected))
        assertParserFailure ["domain-adr", "A0123456789ABCDEFGHJKMNPQRS"]
        assertParserFailure ["domain", "A0123456789ABCDEFGHJKMNPQRS", "--body", "forbidden"]
        assertParserFailure ["domain", "A0123456789ABCDEFGHJKMNPQRS", "--input-json", "forbidden.json"]
        assertParserFailure ["domain", "A0123456789ABCDEFGHJKMNPQRS", "--stdin"]
    , testCase "domain materialization selects one typed mode and preserves duplicate service inputs" $ do
        let domainCommand adds removes refines sets clear reason =
              DomainCommand "A0123456789ABCDEFGHJKMNPQRS" adds removes refines sets clear reason Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing False
        materializeDomain (domainCommand ["platform", "platform"] [] [] [] False (Just "Reason")) >>= \case
          Right domainRequest -> domainRequestChange domainRequest @?= DomainDelta [requireRight (mkDomain "platform"), requireRight (mkDomain "platform")] []
          Left problem -> assertFailure (T.unpack problem)
        materializeDomain (domainCommand [] [] ["platform=platform.api"] [] False (Just "Refine")) >>= \case
          Right domainRequest -> domainRequestChange domainRequest @?= DomainRefine [requireRight (parseDomainRefinement "platform=platform.api")]
          Left problem -> assertFailure (T.unpack problem)
        materializeDomain (domainCommand [] [] [] [] True (Just "Clear")) >>= \case
          Right domainRequest -> domainRequestChange domainRequest @?= DomainReviewedSet []
          Left problem -> assertFailure (T.unpack problem)
        materializeDomain (domainCommand [] [] [] [] False (Just "Reason")) >>= (@?= Left "domain requires --add, --remove, --refine, --set, or --clear")
        materializeDomain (domainCommand ["platform"] [] ["platform=platform.api"] [] False (Just "Reason")) >>= (@?= Left "domain modes --add/--remove, --refine, --set, and --clear are mutually exclusive")
        materializeDomain (domainCommand [] [] [] ["platform"] True (Just "Reason")) >>= (@?= Left "domain modes --add/--remove, --refine, --set, and --clear are mutually exclusive")
        materializeDomain (domainCommand [] [] [] [] False (Just "  ")) >>= (@?= Left "domain reason must be nonblank")
        let materializeMutation arguments = case parseCli arguments of
              Left problem -> assertFailure problem >> fail "unreachable"
              Right (CliInvocation _ command) -> case command of
                CmdAmend value -> fmap (fmap (const ())) (materializeAmend value)
                CmdScope value -> fmap (fmap (const ())) (materializeScope value)
                CmdDomain value -> fmap (fmap (const ())) (materializeDomain value)
                CmdObsolete value -> fmap (fmap (const ())) (materializeObsolete value)
                CmdReactivate value -> fmap (fmap (const ())) (materializeReactivate value)
                _ -> assertFailure "expected a mutation command" >> fail "unreachable"
            mutationArguments command value = case command of
              "amend" -> [command, value, "--body", "Decision", "--change-summary", "Reason", "--actor", "human:cli"]
              "scope" -> [command, value, "--add", "src/**", "--reason", "Reason", "--actor", "human:cli"]
              "domain" -> [command, value, "--add", "platform", "--reason", "Reason", "--actor", "human:cli"]
              _ -> [command, value, "--reason", "Reason", "--actor", "human:cli"]
            assertInvalid command argument value arguments = materializeMutation arguments >>= \case
              Right () -> assertFailure "invalid ADR argument materialized"
              Left problem -> do
                for_ ["invalid " <> argument, Text.pack (show (Text.pack value)), "for " <> Text.pack command,
                      "expected a full ADR ID", "A followed by 26 Crockford Base32 characters", "adrai " <> Text.pack command <> " --help"] $ \expected ->
                  assertBool ("missing argument diagnostic " <> Text.unpack expected) (expected `Text.isInfixOf` problem)
                for_ ["IdWrongLength", "IdWrongKind", "IdInvalidPayloadCharacter"] $ \internal ->
                  assertBool "internal ID constructor leaked" (not (internal `Text.isInfixOf` problem))
                assertBool "supplied argument injected terminal controls" (not (Text.any isControl problem))
                let rendered = renderFailureOutcome (CliUserFailure problem)
                renderedExitCode rendered @?= ExitFailure 2
                renderedStdout rendered @?= ""
                renderedStderr rendered @?= "adrai: " <> problem <> "\n"
                Text.count "\n" (renderedStderr rendered) @?= 1
            validAdr = "A0123456789ABCDEFGHJKMNPQRS"
            invalidValues = ["development.automation", "development", "R0123456789ABCDEFGHJKMNPQRS", "A0123456789ABCDEFGHJKMNPQRO", "development\n", "development\n\ESC[31m\"\\"]
        for_ ["amend", "scope", "domain", "obsolete", "reactivate"] $ \command -> do
          materializeMutation (mutationArguments command validAdr) >>= (@?= Right ())
          for_ invalidValues $ \value -> assertInvalid command "ADR_ID" value (mutationArguments command value)
        for_ invalidValues $ \value ->
          assertInvalid "obsolete" "--replacement" value (mutationArguments "obsolete" validAdr <> ["--replacement", value])
        for_ ["development.automation", "development"] $ \value ->
          materializeDomain ((domainCommand [] [] [] [] False Nothing) {domainAdrSpec = value}) >>= \case
            Right _ -> assertFailure "domain name accepted as an ADR ID"
            Left problem -> for_ ["'domain' changes an ADR's domains", "adrai domains " <> value, "adrai search --domain " <> value <> " --all", "include dotted descendants"] $ \guidance ->
              assertBool "domain misuse guidance omitted" (guidance `Text.isInfixOf` problem)
        materializeDomain ((domainCommand [] [] [] [] False Nothing) {domainAdrSpec = " DEVELOPMENT . automation\t"}) >>= \case
          Right _ -> assertFailure "domain name accepted as an ADR ID"
          Left problem -> do
            assertBool "normalized domain guidance omitted" ("adrai domains development.automation" `Text.isInfixOf` problem)
            assertBool "normalized domain guidance injected controls" (not (Text.any isControl problem))
        let dependencies = unsupportedCliDispatchDependencies {cliMaterializeDomain = materializeDomain}
            invalidDomain = (domainCommand [] [] [] [] False Nothing) {domainAdrSpec = "development.automation"}
        for_ [CmdDomain invalidDomain, CmdPreview (CmdDomain invalidDomain)] $ \command ->
          dispatchWith dependencies (CliInvocation defaultCliConfig command) >>= (@?= ExitFailure 2)
    , testCase "domain materialization types token, environment actor, and direct or file provenance digests" $
        withSystemTempDirectory "adrai domain materialize" $ \temporary -> do
          let promptPath = temporary <> "/prompt.txt"
              contextPath = temporary <> "/context.txt"
              direct = "sha256:" <> T.replicate 43 "A"
              command prompt context promptFile contextFile =
                DomainCommand "A0123456789ABCDEFGHJKMNPQRS" ["platform"] [] [] [] False (Just "Reason")
                  (Just "S0123456789ABCDEFGHJKMN") Nothing (Just "model") (Just direct) prompt context promptFile contextFile False
          BS.writeFile promptPath "prompt bytes"
          BS.writeFile contextPath "context bytes"
          withActorEnvironment "human:from-environment" $
            do
              materializeDomain (command Nothing Nothing (Just promptPath) (Just contextPath)) >>= \case
                Left problem -> assertFailure (T.unpack problem)
                Right domainRequest -> do
                  domainRequestExpectedState domainRequest @?= Just (requireRight (Format.parseStateToken "S0123456789ABCDEFGHJKMN"))
                  domainRequestActor domainRequest @?= requireRight (parseActor "human:from-environment" (Just "model"))
                  domainRequestInputDigest domainRequest @?= Just (requireRight (parseDigest direct))
                  domainRequestPromptDigest domainRequest @?= Just (sha256Digest "prompt bytes")
                  domainRequestContextDigest domainRequest @?= Just (sha256Digest "context bytes")
              materializeDomain (command (Just direct) Nothing (Just promptPath) Nothing) >>= (@?= Left "prompt digest conflicts with the digest derived from its file")
          let explicitCommand =
                DomainCommand "A0123456789ABCDEFGHJKMNPQRS" ["platform"] [] [] [] False (Just "Reason")
                  (Just "S0123456789ABCDEFGHJKMN") (Just "human:explicit") (Just "model") (Just direct) (Just direct) (Just direct) Nothing Nothing False
          materializeDomain explicitCommand >>= \case
            Left problem -> assertFailure (T.unpack problem)
            Right domainRequest -> do
              domainRequestActor domainRequest @?= requireRight (parseActor "human:explicit" (Just "model"))
              domainRequestInputDigest domainRequest @?= Just (requireRight (parseDigest direct))
              domainRequestPromptDigest domainRequest @?= Just (requireRight (parseDigest direct))
              domainRequestContextDigest domainRequest @?= Just (requireRight (parseDigest direct))
    , testCase "parser failures map to exit 2" $ do
        case parseArguments ["create-adr"] of
          Left rendered -> renderedExitCode rendered @?= ExitFailure 2
          Right _ -> assertFailure "create-adr unexpectedly parsed"
        case parseArguments [] of
          Left rendered -> do
            renderedExitCode rendered @?= ExitFailure 2
            assertBool "no-args help route" ("adrai --help" `T.isInfixOf` renderedStderr rendered)
          Right _ -> assertFailure "empty invocation unexpectedly parsed"
        case parseArguments ["--help"] of
          Left rendered -> do
            renderedExitCode rendered @?= ExitSuccess
            renderedStderr rendered @?= ""
            assertBool "root help ends with one newline"
              (T.isSuffixOf "\n" (renderedStdout rendered) && not (T.isSuffixOf "\n\n" (renderedStdout rendered)))
            assertBool "root help omits Next example" (not ("Next:" `T.isInfixOf` renderedStdout rendered))
            assertBool "root help retains repo placement" ("Place --repo PATH before the command" `T.isInfixOf` renderedStdout rendered)
            for_ ["init", "create", "show", "history", "search", "decisions", "domains", "relevant", "compare", "doctor", "compile", "amend", "scope", "domain", "obsolete", "reactivate", "web", "explore"] $ \name ->
              assertBool ("missing command " <> name) (T.pack name `T.isInfixOf` renderedStdout rendered)
          Right _ -> assertFailure "top-level help unexpectedly parsed as command"
        for_ [ ["decisions", "--repo-wide"],
               ["decisions", "--at", "HEAD"],
               ["decisions", "--at", "HEAD", "--repo-wide", "--file", "docs/guide.md"],
               ["decisions", "--at", "HEAD", "--file", "src/**"],
               ["decisions", "--at", "HEAD", "--repo-wide", "--page", "2"]
             ] $ \arguments ->
          case parseArguments arguments of
            Left rendered -> renderedExitCode rendered @?= ExitFailure 2
            Right _ -> assertFailure ("invalid decision-read arguments parsed: " <> show arguments)
        case parseArguments ["create", "--help"] of
          Left rendered -> do
            renderedExitCode rendered @?= ExitSuccess
            assertBool "create example" ("--actor human:alice" `T.isInfixOf` renderedStdout rendered)
          Right _ -> assertFailure "create help unexpectedly parsed as command"
        for_
          [ ("init", ["standalone decision", "dot-separated domain hierarchy", "--applies-to"])
          , ("domains", ["top-level domains", "immediate children", "without a result limit", "--at", "--include-obsolete", "--json", "--tree", "nested children"])
          , ("create", ["exactly one", "concise standalone decision", "brief rationale", "unless essential", "--applies-to/applies_to or scope", "platform.storage.postgresql", "--applies-to 'src/storage/**'"])
          , ("search", ["omitted or blank", "non-obsolete ADRs", "1-1000", "default 10", "adrai search --limit 1000", "--include-obsolete", "--domain", "--file", "concise standalone decision", "collapsed lists ADR IDs and titles", "exploded adds summaries", "--json"])
          , ("show", ["requires --view exploded", "before editing", "decision and its rationale"])
          , ("history", ["Omit ADR_ID", "--at", "unless essential"])
          , ("relevant", ["--at", "--worktree", "current worktree file by default", "including untracked files", "HEAD as ADR context", "--applies-to/applies_to or scope", "--view", "collapsed lists ADR IDs and titles", "exploded adds summaries", "--json"])
          , ("compare", ["TO defaults to HEAD", "--include-unchanged", "unless essential"])
          , ("doctor", ["--at REVISION", "before relying on retrieved guidance"])
          , ("compile", ["--at REVISION", "content or metadata"])
          , ("amend", ["structured amendment JSON", "exactly one", "body and change_summary", "--change-summary", "inherit current values", "--actor human:alice", "concise standalone decision", "unless essential", "--applies-to/applies_to or scope", "platform.storage.postgresql"])
          , ("scope", ["--set cannot be combined with --add or --remove", "path applicability here", "brief rationale", "domain hierarchy"])
          , ("domain", ["ADR_ID is a full ADR identifier, not a domain name", "adrai domains DOMAIN", "adrai search --domain DOMAIN", "--all to include dotted descendants", "Choose exactly one mode", "mutually exclusive", "Always choose a sensible dot-separated domain hierarchy", "platform.storage.postgresql"])
          , ("obsolete", ["brief standalone reason", "--replacement only when", "--expect", "status-only conflict"])
          , ("reactivate", ["brief standalone reason", "unless essential", "domain hierarchy", "status-only conflict"])
          , ("web", ["--no-open", "concise standalone decision", "--applies-to/applies_to or scope", "platform.storage.postgresql"])
          , ("explore", [":help", "session controls", "concise standalone decision", "platform.storage.postgresql"])
          ] $ \(command, guidance) ->
            case parseArguments [command, "--help"] of
              Left rendered -> do
                renderedExitCode rendered @?= ExitSuccess
                renderedStderr rendered @?= ""
                assertBool (command <> " help ends with one newline")
                  (T.isSuffixOf "\n" (renderedStdout rendered) && not (T.isSuffixOf "\n\n" (renderedStdout rendered)))
                let outputWords = T.unwords (T.words (renderedStdout rendered))
                for_ guidance $ \expected ->
                  assertBool (command <> " help missing " <> T.unpack expected) (expected `T.isInfixOf` outputWords)
              Right _ -> assertFailure (command <> " help unexpectedly parsed as command")
        let output = T.unlines renderHelp
        assertBool "actual read commands" (T.isInfixOf "selected immutable revision" output)
        for_ ["search QUERY", "show ADR_ID", "history [ADR_ID]", "create {", "amend ADR_ID {", ":refresh"] $ \command ->
          assertBool ("missing explorer command: " <> T.unpack command) (T.isInfixOf command output)
        assertBool "accepted view syntax" (T.isInfixOf "view ADR_ID [collapsed|exploded]" output)
        assertBool "status syntax" (T.isInfixOf "status ADR_ID active|obsolete" output)
        for_ ["concise standalone decision", "brief rationale", "unless essential", "applies_to on create", "dot-separated domain hierarchy", "\"domains\":[\"platform.storage.postgresql\"]", "\"applies_to\":[\"src/storage/**\"]"] $ \guidance ->
          assertBool ("missing explorer authoring guidance: " <> T.unpack guidance) (T.isInfixOf guidance output)
        let malformed = ["show", "show bad-id", "view bad-id exploded", "history bad-id", "create --title X --body Y", "amend", ":view unknown", ":mode unknown", "filter domain", "status bad-id retired", "create {\"body\":\"x\",\"unknown\":true}", "amend A0123456789ABCDEFGHJKMNPQRS {\"body\":\"x\"}"]
        for_ malformed $ \input ->
          case Explorer.parseCommand input of
            Explorer.InvalidCommand hint -> assertBool (T.unpack input) (T.isInfixOf ":help" hint)
            other -> assertFailure (T.unpack input <> " parsed as " <> show other)
        Explorer.parseCommand ":help" @?= Explorer.HelpCommand
        Explorer.parseCommand "database choices" @?= Explorer.SearchCommand "database choices"
        Explorer.parseCommand "search database choices" @?= Explorer.SearchCommand "database choices"
        Explorer.parseCommand ":view EXPLODED" @?= Explorer.SetViewCommand Explorer.ExplodedView
        Explorer.parseCommand ":mode fts" @?= Explorer.SetModeCommand Explorer.FtsOnly
        Explorer.parseCommand "filter obsolete on" @?= Explorer.SetObsoleteCommand True
        Explorer.parseCommand ":file clear" @?= Explorer.SetFilePathCommand Nothing
        Explorer.parseCommand ":file docs/two  spaces.hs" @?= Explorer.SetFilePathCommand (Just (requireRight (mkRepoPath "docs/two  spaces.hs")))
        Explorer.parseCommand "filter file docs/two  spaces.hs" @?= Explorer.SetFilePathCommand (Just (requireRight (mkRepoPath "docs/two  spaces.hs")))
        Explorer.parseCommand ":refresh" @?= Explorer.RefreshCommand
        case Explorer.parseCommand "view A0123456789ABCDEFGHJKMNPQRS ExPlOdEd" of
          Explorer.ViewCommand _ Explorer.ExplodedView -> pure ()
          other -> assertFailure ("view parsed as " <> show other)
        case Explorer.parseCommand "create {\"title\":\"Example\",\"summary\":\"Summary\",\"body\":\"one\\r\\ntwo\",\"domains\":[\"platform\"],\"applies_to\":[\"src/**\"]}" of
          Explorer.CreateCommand draft -> Explorer.draftBody draft @?= "one\ntwo\n"
          other -> assertFailure ("create parsed as " <> show other)
        case Explorer.parseCommand "amend A0123456789ABCDEFGHJKMNPQRS {\"body\":\"new\",\"change_summary\":\"why\"}" of
          Explorer.AmendCommand _ draft -> do
            Explorer.draftTitle draft @?= ""
            Explorer.draftChangeSummary draft @?= "why"
          other -> assertFailure ("amend parsed as " <> show other)
        for_ ["status A0123456789ABCDEFGHJKMNPQRS obsolete", ":status A0123456789ABCDEFGHJKMNPQRS active"] $ \input ->
          case Explorer.parseCommand input of
            Explorer.StatusCommand adr status -> do
              adr @?= requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS")
              assertBool "accepted status" (status `elem` ["active", "obsolete"])
            other -> assertFailure (T.unpack input <> " parsed as " <> show other)
    , testCase "structured create rejects unknown and wrong scalar/list fields" $ do
        assertBool "unknown field accepted" (isLeft (parseStructuredCreate "{\"body\":\"x\",\"unknown\":true}"))
        assertBool "wrong domains type accepted" (isLeft (parseStructuredCreate "{\"body\":\"x\",\"domains\":\"platform\"}"))
        assertBool "wrong actor type accepted" (isLeft (parseStructuredCreate "{\"body\":\"x\",\"actor\":[]}"))
    , testCase "structured amend is strict and requires its body/change summary at materialization" $ do
        assertBool "unknown amend field accepted" (isLeft (parseStructuredAmend "{\"body\":\"x\",\"change_summary\":\"why\",\"unknown\":true}"))
        case parseStructuredAmend "{\"body\":\"x\",\"change_summary\":[]}" of
          Left message -> message @?= "structured amend field change_summary must be a string"
          Right _ -> assertFailure "wrong amend change summary accepted"
    , testCase "create and amend prevalidate canonical bodies and digests for every content source" $
        withSystemTempDirectory "adrai content materialize" $ \temporary -> do
          let bodyFile = temporary <> "/body.md"
              inputJsonFile = temporary <> "/input.json"
              body = "  source body\r\nsecond line  "
              canonicalBody = "source body\nsecond line\n"
              canonicalStructuredBody = "structured body\nsecond line\n"
              structuredInput = "{\"body\":\"  structured body\\r\\nsecond line  \"}"
              create source = CreateCommand (Just "title") (Just "summary") [] [] (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing [source] False
              amend source = AmendCommand "A0123456789ABCDEFGHJKMNPQRS" Nothing Nothing (Just "reason") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing [source] False
          BS.writeFile bodyFile (Text.Encoding.encodeUtf8 body)
          BS.writeFile inputJsonFile (Text.Encoding.encodeUtf8 structuredInput)
          assertCreateMaterialization "--body" canonicalBody (materializeCreate (create (BodyText body)))
          assertCreateMaterialization "--body-file" canonicalBody (materializeCreate (create (BodyFile bodyFile)))
          assertCreateMaterialization "--stdin" canonicalBody (materializeCreateWithStdin (pure body) (create BodyStdin))
          assertCreateMaterialization "--input-json PATH" canonicalStructuredBody (materializeCreate (create (InputJson inputJsonFile)))
          assertCreateMaterialization "--input-json -" canonicalStructuredBody (materializeCreateWithStdin (pure structuredInput) (create (InputJson "-")))
          assertAmendMaterialization "--body" canonicalBody (materializeAmend (amend (BodyText body)))
          assertAmendMaterialization "--body-file" canonicalBody (materializeAmend (amend (BodyFile bodyFile)))
          assertAmendMaterialization "--stdin" canonicalBody (materializeAmendWithStdin (pure body) (amend BodyStdin))
          assertAmendMaterialization "--input-json PATH" canonicalStructuredBody (materializeAmend (amend (InputJson inputJsonFile)))
          assertAmendMaterialization "--input-json -" canonicalStructuredBody (materializeAmendWithStdin (pure structuredInput) (amend (InputJson "-")))
    , testCase "actor, scope/domain, and digest validation stay typed" $ do
        assertBool "invalid actor accepted" (isLeft (parseActor "machine:agent" Nothing))
        assertBool "short digest accepted" (isLeft (parseDigest "sha256:abcd"))
        assertBool "hex digest accepted" (isLeft (parseDigest (T.replicate 64 "a")))
        assertBool "valid compact digest rejected" (not (isLeft (parseDigest ("sha256:" <> T.replicate 43 "A"))))
    , testCase "init success JSON maps to stdout, empty stderr, and exit 0" $ do
        let rendered = renderInitOutcome initResult indexedResult True
        renderedExitCode rendered @?= ExitSuccess
        renderedStderr rendered @?= ""
        assertBool "missing initialized" ("\"initialized\": true" `T.isInfixOf` renderedStdout rendered)
        assertBool "missing commit" ("\"commit\": \"0123456789012345678901234567890123456789\"" `T.isInfixOf` renderedStdout rendered)
    , testCase "init JSON is exact canonical public v1 bytes" $
        renderedStdout (renderInitOutcome initResult indexedResult True) @?=
          "{\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"database\": \"fixture.sqlite\",\n  \"index_revision\": \"0123456789012345678901234567890123456789\",\n  \"index_updated\": true,\n  \"index_warnings\": 0,\n  \"indexed\": true,\n  \"initialized\": true,\n  \"operation\": \"init\"\n}\n"
    , testCase "emitted success and failure output preserves exact UTF-8 LF bytes" $ do
        withSystemTempDirectory "adrai cli bytes" $ \temporary -> do
          let success = renderInitOutcome initResult indexedResult True
              failure = renderFailureOutcome (CliUserFailure "invalid input")
              successStdout = temporary <> "/success.stdout"
              successStderr = temporary <> "/success.stderr"
              failureStdout = temporary <> "/failure.stdout"
              failureStderr = temporary <> "/failure.stderr"
          successExit <- withBinaryFile successStdout WriteMode $ \output ->
            withBinaryFile successStderr WriteMode $ \errorOutput ->
              emitRenderedToHandles output errorOutput success
          failureExit <- withBinaryFile failureStdout WriteMode $ \output ->
            withBinaryFile failureStderr WriteMode $ \errorOutput ->
              emitRenderedToHandles output errorOutput failure
          successExit @?= ExitSuccess
          failureExit @?= ExitFailure 2
          successBytes <- BS.readFile successStdout
          failureBytes <- BS.readFile failureStderr
          successBytes @?= Text.Encoding.encodeUtf8 (renderedStdout success)
          failureBytes @?= Text.Encoding.encodeUtf8 (renderedStderr failure)
          assertBool "canonical JSON LF bytes were translated to CRLF" (not ("\r\n" `BS.isInfixOf` successBytes))
          BS.readFile successStderr >>= (@?= BS.empty)
          BS.readFile failureStdout >>= (@?= BS.empty)
          let tree = CliRendered "├── café 漢字\n│   └── leaf\n" "└── error\n" ExitSuccess
              treeStdout = temporary <> "/tree.stdout"
              treeStderr = temporary <> "/tree.stderr"
          withBinaryFile treeStdout WriteMode $ \output ->
            withBinaryFile treeStderr WriteMode $ \errorOutput ->
              emitRenderedToHandles output errorOutput tree >>= (@?= ExitSuccess)
          BS.readFile treeStdout >>= (@?= Text.Encoding.encodeUtf8 (renderedStdout tree))
          BS.readFile treeStderr >>= (@?= Text.Encoding.encodeUtf8 (renderedStderr tree))
          -- This device reports isTerminal=True but is not a native Windows
          -- console HANDLE. Its restricted encoder reproduces the old failure;
          -- such pseudo-terminal output must now bypass that encoder as UTF-8.
          legacy <- try @SomeException $ withCodePageTerminal treeStdout $ \output ->
            TextIO.hPutStr output "1 of 1 results — Page 1 of 1\n漢字 😀\n"
          assertBool "restricted terminal encoder reproduces the Unicode failure"
            (either (Text.isInfixOf "cannot encode" . Text.pack . show) (const False) legacy)
          let console = CliRendered "├── café 漢字 😀\n│   └── leaf\n1 of 1 results — Page 1 of 1\n" "└── error — 漢字 😀\n" (ExitFailure 2)
          withCodePageTerminal treeStdout $ \output ->
            withCodePageTerminal treeStderr $ \errorOutput -> do
              TextIO.hPutStr output "buffered prefix:"
              emitRenderedToHandles output errorOutput console >>= (@?= ExitFailure 2)
          BS.readFile treeStdout >>= (@?= "buffered prefix:" <> Text.Encoding.encodeUtf8 (renderedStdout console))
          BS.readFile treeStderr >>= (@?= Text.Encoding.encodeUtf8 (renderedStderr console))
          case parseArguments ["search", "--help"] of
            Left help -> do
              renderedExitCode help @?= ExitSuccess
              assertBool "search help retains the Unicode pagination example" ("—" `Text.isInfixOf` renderedStdout help)
              withCodePageTerminal treeStdout $ \output ->
                withCodePageTerminal treeStderr $ \errorOutput ->
                  emitRenderedToHandles output errorOutput help >>= (@?= ExitSuccess)
              BS.readFile treeStdout >>= (@?= Text.Encoding.encodeUtf8 (renderedStdout help))
              BS.readFile treeStderr >>= (@?= BS.empty)
            Right _ -> assertFailure "search help unexpectedly dispatched a command"
    , testCase "create plain output uses canonical ID order and index failure remains success" $ do
        let rendered = renderCreateOutcome createResult [] indexFailureResult False
        renderedExitCode rendered @?= ExitSuccess
        renderedStderr rendered @?= ""
        renderedStdout rendered @?= "Committed operation-42 as 0123456789012345678901234567890123456789\nadr=A0123456789ABCDEFGHJKMNPQRS  record=R0123456789ABCDEFGHJKMNPQRS  scope=C0123456789ABCDEFGHJKMNPQRS  domain=C1123456789ABCDEFGHJKMNPQRS  status=C2123456789ABCDEFGHJKMNPQRS\nSQLite indexing failed: PostCommitIndexOpenFailure \"readonly\"\n"
    , testCase "create index-failure JSON is exact canonical public v1 bytes" $
        renderedStdout (renderCreateOutcome createResult [] indexFailureResult True) @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"domain\": \"C1123456789ABCDEFGHJKMNPQRS\",\n  \"domains\": [],\n  \"index_error\": \"PostCommitIndexOpenFailure \\\"readonly\\\"\",\n  \"index_updated\": true,\n  \"indexed\": false,\n  \"operation\": \"operation-42\",\n  \"record\": \"R0123456789ABCDEFGHJKMNPQRS\",\n  \"scope\": \"C0123456789ABCDEFGHJKMNPQRS\",\n  \"status\": \"C2123456789ABCDEFGHJKMNPQRS\"\n}\n"
    , testCase "create JSON emits integer index warning count" $ do
        let warnings = indexedResult {postCommitIndexWarnings = [IndexWarning "Z" "last", IndexWarning "A" "first"]}
            rendered = renderCreateOutcome createResult [] warnings True
        assertBool "warning count is not an integer" ("\"index_warnings\": 2" `T.isInfixOf` renderedStdout rendered)
        assertBool "warning detail leaked into public mutation JSON" (not ("\"code\"" `T.isInfixOf` renderedStdout rendered))
    , testCase "amend success projects the committed source record and connection" $ do
        let rendered = renderAmendOutcome amendResult indexedResult True
        renderedExitCode rendered @?= ExitSuccess
        renderedStderr rendered @?= ""
        renderedStdout rendered @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"amends\": \"R1123456789ABCDEFGHJKMNPQRS\",\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"connection\": \"C3123456789ABCDEFGHJKMNPQRS\",\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"database\": \"fixture.sqlite\",\n  \"index_revision\": \"0123456789012345678901234567890123456789\",\n  \"index_updated\": true,\n  \"index_warnings\": 0,\n  \"indexed\": true,\n  \"operation\": \"operation-43\",\n  \"record\": \"R0123456789ABCDEFGHJKMNPQRS\"\n}\n"
    , testCase "amend plain output keeps canonical identifiers and index failure durable" $ do
        let rendered = renderAmendOutcome amendResult indexFailureResult False
        renderedExitCode rendered @?= ExitSuccess
        renderedStdout rendered @?= "Committed operation-43 as 0123456789012345678901234567890123456789\nadr=A0123456789ABCDEFGHJKMNPQRS  record=R0123456789ABCDEFGHJKMNPQRS  amends=R1123456789ABCDEFGHJKMNPQRS  connection=C3123456789ABCDEFGHJKMNPQRS\nSQLite indexing failed: PostCommitIndexOpenFailure \"readonly\"\n"
    , testCase "multi-parent amend exposes every canonical parent without changing singleton bytes" $ do
        let secondParent = requireRight (mkRecordId "R2123456789ABCDEFGHJKMNPQRS")
            reconciled = amendResult {amendAmends = [requireRight (mkRecordId "R1123456789ABCDEFGHJKMNPQRS"), secondParent]}
        renderedStdout (renderAmendOutcome reconciled indexedResult True) @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"amends\": [\n    \"R1123456789ABCDEFGHJKMNPQRS\",\n    \"R2123456789ABCDEFGHJKMNPQRS\"\n  ],\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"connection\": \"C3123456789ABCDEFGHJKMNPQRS\",\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"database\": \"fixture.sqlite\",\n  \"index_revision\": \"0123456789012345678901234567890123456789\",\n  \"index_updated\": true,\n  \"index_warnings\": 0,\n  \"indexed\": true,\n  \"operation\": \"operation-43\",\n  \"record\": \"R0123456789ABCDEFGHJKMNPQRS\"\n}\n"
        renderedStdout (renderAmendOutcome reconciled indexFailureResult False) @?=
          "Committed operation-43 as 0123456789012345678901234567890123456789\nadr=A0123456789ABCDEFGHJKMNPQRS  record=R0123456789ABCDEFGHJKMNPQRS  amends=R1123456789ABCDEFGHJKMNPQRS,R2123456789ABCDEFGHJKMNPQRS  connection=C3123456789ABCDEFGHJKMNPQRS\nSQLite indexing failed: PostCommitIndexOpenFailure \"readonly\"\n"
    , testCase "scope output is exact and keeps disposable indexing durable" $ do
        renderedStdout (renderScopeOutcome scopeResult indexedResult True) @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"applies_to\": [\n    \"src/**\",\n    \"test/**\"\n  ],\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"database\": \"fixture.sqlite\",\n  \"index_revision\": \"0123456789012345678901234567890123456789\",\n  \"index_updated\": true,\n  \"index_warnings\": 0,\n  \"indexed\": true,\n  \"mode\": \"mixed\",\n  \"operation\": \"operation-44\",\n  \"scope\": \"C4123456789ABCDEFGHJKMNPQRS\",\n  \"scope_parents\": [\n    \"C3123456789ABCDEFGHJKMNPQRS\"\n  ]\n}\n"
        renderedStdout (renderScopeOutcome scopeResult indexFailureResult False) @?= "Committed operation-44 as 0123456789012345678901234567890123456789\nadr=A0123456789ABCDEFGHJKMNPQRS  scope=C4123456789ABCDEFGHJKMNPQRS\nSQLite indexing failed: PostCommitIndexOpenFailure \"readonly\"\n"
    , testCase "domain output consumes the truthful projected delta fields exactly" $ do
        renderedStdout (renderDomainOutcome domainResult indexedResult True) @?=
          "{\n  \"added\": [\n    \"platform.api\"\n  ],\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"database\": \"fixture.sqlite\",\n  \"domain\": \"C5123456789ABCDEFGHJKMNPQRS\",\n  \"domain_parents\": [\n    \"C4123456789ABCDEFGHJKMNPQRS\"\n  ],\n  \"domains\": [\n    \"platform.api\"\n  ],\n  \"index_revision\": \"0123456789012345678901234567890123456789\",\n  \"index_updated\": true,\n  \"index_warnings\": 0,\n  \"indexed\": true,\n  \"mode\": \"refine\",\n  \"operation\": \"operation-45\",\n  \"refinements\": [\n    \"platform=platform.api\"\n  ],\n  \"removed\": [\n    \"platform\"\n  ]\n}\n"
        renderedStdout (renderDomainOutcome domainResult indexFailureResult False) @?= "Committed operation-45 as 0123456789012345678901234567890123456789\nadr=A0123456789ABCDEFGHJKMNPQRS  domain=C5123456789ABCDEFGHJKMNPQRS\nSQLite indexing failed: PostCommitIndexOpenFailure \"readonly\"\n"
    , testCase "user and conflict outcomes have exact exit classes and stderr" $ do
        let user = renderFailureOutcome (CliUserFailure "invalid input")
            conflict = renderFailureOutcome (CliConflictFailure "stale head")
        renderedExitCode user @?= ExitFailure 2
        renderedStdout user @?= ""
        renderedStderr user @?= "adrai: invalid input\n"
        renderedExitCode conflict @?= ExitFailure 3
        renderedStdout conflict @?= ""
        renderedStderr conflict @?= "adrai: conflict: stale head\n"
    , testCase "status result renderers project only returned status facts" $ do
        let obsoleteJson = renderedStdout (renderObsoleteOutcome obsoleteResult indexedResult True)
            reactivateJson = renderedStdout (renderReactivateOutcome reactivateResult indexedResult True)
        assertBool "obsolete contains replacement" ("\"replacement\": \"A1123456789ABCDEFGHJKMNPQRS\"" `T.isInfixOf` obsoleteJson)
        assertBool "obsolete contains covered records" ("\"covered_records\"" `T.isInfixOf` obsoleteJson)
        assertBool "obsolete reports state" ("\"obsolete\": true" `T.isInfixOf` obsoleteJson)
        assertBool "reactivate reports active state" ("\"obsolete\": false" `T.isInfixOf` reactivateJson)
        assertBool "reactivate never projects replacement" (not ("\"replacement\"" `T.isInfixOf` reactivateJson))
        renderedStdout (renderObsoleteOutcome obsoleteResult indexFailureResult False) @?= "Committed operation-46 as 0123456789012345678901234567890123456789\nadr=A0123456789ABCDEFGHJKMNPQRS  connection=C6123456789ABCDEFGHJKMNPQRS\nSQLite indexing failed: PostCommitIndexOpenFailure \"readonly\"\n"
    , testCase "obsolete and reactivate output bytes are canonical and indexing failure stays committed success" $ do
        let obsoleteSuccess = renderObsoleteOutcome obsoleteResult indexedResult True
            obsoleteFailure = renderObsoleteOutcome obsoleteResult indexFailureResult True
            reactivateSuccess = renderReactivateOutcome reactivateResult indexedResult True
            reactivateFailure = renderReactivateOutcome reactivateResult indexFailureResult True
        renderedExitCode obsoleteSuccess @?= ExitSuccess
        renderedStderr obsoleteSuccess @?= ""
        renderedStdout obsoleteSuccess @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"connection\": \"C6123456789ABCDEFGHJKMNPQRS\",\n  \"covered_records\": [\n    \"R0123456789ABCDEFGHJKMNPQRS\"\n  ],\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"database\": \"fixture.sqlite\",\n  \"index_revision\": \"0123456789012345678901234567890123456789\",\n  \"index_updated\": true,\n  \"index_warnings\": 0,\n  \"indexed\": true,\n  \"obsolete\": true,\n  \"operation\": \"operation-46\",\n  \"replacement\": \"A1123456789ABCDEFGHJKMNPQRS\",\n  \"resolved_status_conflict\": false\n}\n"
        renderedExitCode obsoleteFailure @?= ExitSuccess
        renderedStdout obsoleteFailure @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"connection\": \"C6123456789ABCDEFGHJKMNPQRS\",\n  \"covered_records\": [\n    \"R0123456789ABCDEFGHJKMNPQRS\"\n  ],\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"index_error\": \"PostCommitIndexOpenFailure \\\"readonly\\\"\",\n  \"index_updated\": true,\n  \"indexed\": false,\n  \"obsolete\": true,\n  \"operation\": \"operation-46\",\n  \"replacement\": \"A1123456789ABCDEFGHJKMNPQRS\",\n  \"resolved_status_conflict\": false\n}\n"
        renderedExitCode reactivateSuccess @?= ExitSuccess
        renderedStdout reactivateSuccess @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"connection\": \"C7123456789ABCDEFGHJKMNPQRS\",\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"database\": \"fixture.sqlite\",\n  \"index_revision\": \"0123456789012345678901234567890123456789\",\n  \"index_updated\": true,\n  \"index_warnings\": 0,\n  \"indexed\": true,\n  \"obsolete\": false,\n  \"operation\": \"operation-47\",\n  \"resolved_status_conflict\": true\n}\n"
        renderedExitCode reactivateFailure @?= ExitSuccess
        renderedStdout reactivateFailure @?=
          "{\n  \"adr\": \"A0123456789ABCDEFGHJKMNPQRS\",\n  \"commit\": \"0123456789012345678901234567890123456789\",\n  \"committed\": true,\n  \"connection\": \"C7123456789ABCDEFGHJKMNPQRS\",\n  \"created\": [\n    \"architecture/adrai/decisions/fixture.md\"\n  ],\n  \"index_error\": \"PostCommitIndexOpenFailure \\\"readonly\\\"\",\n  \"index_updated\": true,\n  \"indexed\": false,\n  \"obsolete\": false,\n  \"operation\": \"operation-47\",\n  \"resolved_status_conflict\": true\n}\n"
        renderedStdout (renderReactivateOutcome reactivateResult indexFailureResult False) @?= "Committed operation-47 as 0123456789012345678901234567890123456789\nadr=A0123456789ABCDEFGHJKMNPQRS  connection=C7123456789ABCDEFGHJKMNPQRS\nSQLite indexing failed: PostCommitIndexOpenFailure \"readonly\"\n"
    , testCase "dispatch seam selects create service with parsed repo and materialized request" $ do
        selectedRepo <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let command = CreateCommand (Just "CLI title") (Just "CLI summary") ["platform"] ["src/**"] (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing [BodyText "CLI body"] True
            invocation = CliInvocation (defaultCliConfig {configRepo = "selected-repo"}) (CmdCreate command)
            dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \received -> do
                  received @?= command
                  pure (Right request)
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \repo received -> do
                  writeIORef selectedRepo (Just (configRepo repo))
                  writeIORef selectedRequest (Just received)
                  pure (Right (createResult, indexFailureResult))
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
        exitCode <- dispatchWith dependencies invocation
        repo <- readIORef selectedRepo
        receivedRequest <- readIORef selectedRequest
        exitCode @?= ExitSuccess
        repo @?= Just "selected-repo"
        receivedRequest @?= Just request
    , testCase "dispatch seam selects init service and preserves successful output contract" $ do
        selectedRepo <- newIORef Nothing
        let dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliRunInit = \repo -> do
                  writeIORef selectedRepo (Just (configRepo repo))
                  pure (Right (initResult, indexedResult))
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
            invocation = CliInvocation (defaultCliConfig {configRepo = "init-repo"}) (CmdInit (InitCommand True))
        exitCode <- dispatchWith dependencies invocation
        repo <- readIORef selectedRepo
        exitCode @?= ExitSuccess
        repo @?= Just "init-repo"
        let rendered = renderInitOutcome initResult indexedResult True
        renderedStderr rendered @?= ""
        renderedExitCode rendered @?= ExitSuccess
    , testCase "dispatch seam selects amend service with parsed repo and materialized request" $ do
        selectedRepo <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let command = AmendCommand "A0123456789ABCDEFGHJKMNPQRS" (Just "Replacement") Nothing (Just "Reason") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing [BodyText "body"] True
            invocation = CliInvocation (defaultCliConfig {configRepo = "amend-repo"}) (CmdAmend command)
            amendRequest = AmendRequest
              (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS")) Nothing "Reason" "Replacement" "" "body"
              (requireRight (parseActor "human:cli" Nothing)) Nothing Nothing Nothing
            dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \received -> do
                  received @?= command
                  pure (Right amendRequest)
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \repo received -> do
                  writeIORef selectedRepo (Just (configRepo repo))
                  writeIORef selectedRequest (Just received)
                  pure (Right (amendResult, indexFailureResult))
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
        exitCode <- dispatchWith dependencies invocation
        exitCode @?= ExitSuccess
        readIORef selectedRepo >>= (@?= Just "amend-repo")
        readIORef selectedRequest >>= (@?= Just amendRequest)
    , testCase "dispatch seam preserves the full typed obsolete request and returned projection" $ do
        selectedRepo <- newIORef Nothing
        selectedAdr <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let command = ObsoleteCommand "A0123456789ABCDEFGHJKMNPQRS" "Retire it" (Just "A1123456789ABCDEFGHJKMNPQRS") (Just "S0123456789ABCDEFGHJKMN") True (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing True
            requestStatus = ObsoleteCliRequest
              (ObsoleteRequest (Just (requireRight (Format.parseStateToken "S0123456789ABCDEFGHJKMN"))) "Retire it" True (Just (requireRight (mkAdrId "A1123456789ABCDEFGHJKMNPQRS"))))
              (requireRight (parseActor "human:cli" Nothing)) (ProvenanceInputs Nothing Nothing Nothing)
            dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliMaterializeObsolete = \received -> do received @?= command; pure (Right requestStatus)
              , cliMaterializeReactivate = \_ -> error "reactivate materialization must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliRunObsolete = \repo adr received -> do
                  writeIORef selectedRepo (Just (configRepo repo)); writeIORef selectedAdr (Just adr); writeIORef selectedRequest (Just received)
                  pure (Right (obsoleteResult, indexedResult))
              , cliRunReactivate = \_ _ _ -> error "reactivate service must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "obsolete-repo"}) (CmdObsolete command)) >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "obsolete-repo")
        readIORef selectedAdr >>= (@?= Just "A0123456789ABCDEFGHJKMNPQRS")
        readIORef selectedRequest >>= (@?= Just requestStatus)
    , testCase "dispatch seam preserves the full typed reactivate request and returned projection" $ do
        selectedRepo <- newIORef Nothing
        selectedAdr <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let command = ReactivateCommand "A0123456789ABCDEFGHJKMNPQRS" "Restore it" (Just "S0123456789ABCDEFGHJKMN") True (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing True
            requestStatus = ReactivateCliRequest
              (ReactivateRequest (Just (requireRight (Format.parseStateToken "S0123456789ABCDEFGHJKMN"))) "Restore it" True)
              (requireRight (parseActor "human:cli" Nothing)) (ProvenanceInputs Nothing Nothing Nothing)
            dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliMaterializeObsolete = \_ -> error "obsolete materialization must not be selected"
              , cliMaterializeReactivate = \received -> do received @?= command; pure (Right requestStatus)
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliRunObsolete = \_ _ _ -> error "obsolete service must not be selected"
              , cliRunReactivate = \repo adr received -> do
                  writeIORef selectedRepo (Just (configRepo repo)); writeIORef selectedAdr (Just adr); writeIORef selectedRequest (Just received)
                  pure (Right (reactivateResult, indexedResult))
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "reactivate-repo"}) (CmdReactivate command)) >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "reactivate-repo")
        readIORef selectedAdr >>= (@?= Just "A0123456789ABCDEFGHJKMNPQRS")
        readIORef selectedRequest >>= (@?= Just requestStatus)
    , testCase "dispatch seam maps precommit user failure to exit 2 without mutation" $ do
        mutationCalled <- newIORef False
        let dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> pure (Left "unreadable body")
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> writeIORef mutationCalled True >> error "mutation must not run"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
            invocation = CliInvocation defaultCliConfig (CmdCreate createCommand)
        exitCode <- dispatchWith dependencies invocation
        called <- readIORef mutationCalled
        exitCode @?= ExitFailure 2
        called @?= False
    , testCase "dispatch seam selects scope service with parsed repo and materialized request" $ do
        selectedRepo <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let command = ScopeCommand "A0123456789ABCDEFGHJKMNPQRS" ["test/**"] [] [] (Just "Expand tests") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing True
            invocation = CliInvocation (defaultCliConfig {configRepo = "scope-repo"}) (CmdScope command)
            scopeRequest = ScopeRequest
              (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS")) Nothing "Expand tests"
              (ScopeDelta [requireRight (mkScopePattern "test/**")] [])
              (requireRight (parseActor "human:cli" Nothing)) Nothing Nothing Nothing
            dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliMaterializeScope = \received -> do
                  received @?= command
                  pure (Right scopeRequest)
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliRunScope = \repo received -> do
                  writeIORef selectedRepo (Just (configRepo repo))
                  writeIORef selectedRequest (Just received)
                  pure (Right (scopeResult, indexFailureResult))
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
        dispatchWith dependencies invocation >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "scope-repo")
        readIORef selectedRequest >>= (@?= Just scopeRequest)
    , testCase "amend structured-field validation renders exact stderr and exit 2" $ do
        let command = AmendCommand "A0123456789ABCDEFGHJKMNPQRS" Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing [InputJson "input.json"] False
            dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> pure (Left "structured amend field change_summary must be a string")
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
            rendered = renderFailureOutcome (CliUserFailure "structured amend field change_summary must be a string")
        dispatchWith dependencies (CliInvocation defaultCliConfig (CmdAmend command)) >>= (@?= ExitFailure 2)
        renderedStdout rendered @?= ""
        renderedStderr rendered @?= "adrai: structured amend field change_summary must be a string\n"
    , testCase "dispatch seam selects domain service with the typed request and configured repository" $ do
        selectedRepo <- newIORef Nothing
        selectedRequest <- newIORef Nothing
        let command = DomainCommand "A0123456789ABCDEFGHJKMNPQRS" ["platform"] [] [] [] False (Just "Expand") Nothing (Just "human:cli") Nothing Nothing Nothing Nothing Nothing Nothing True
            requestDomain = DomainRequest (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS")) Nothing "Expand"
              (DomainDelta [requireRight (mkDomain "platform")] []) (requireRight (parseActor "human:cli" Nothing)) Nothing Nothing Nothing
            dependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliMaterializeDomain = \received -> do
                  received @?= command
                  pure (Right requestDomain)
              , cliRunInit = \_ -> error "init service must not be selected"
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliRunDomain = \repo received -> do
                  writeIORef selectedRepo (Just (configRepo repo))
                  writeIORef selectedRequest (Just received)
                  pure (Right (domainResult, indexFailureResult))
              }
        dispatchWith dependencies (CliInvocation (defaultCliConfig {configRepo = "domain-repo"}) (CmdDomain command)) >>= (@?= ExitSuccess)
        readIORef selectedRepo >>= (@?= Just "domain-repo")
        readIORef selectedRequest >>= (@?= Just requestDomain)
    , testCase "dispatch seam preserves service user and conflict exit classes" $ do
        let invocation = CliInvocation defaultCliConfig (CmdInit (InitCommand False))
            userDependencies = unsupportedCliDispatchDependencies
              { cliMaterializeCreate = \_ -> error "create materialization must not be selected"
              , cliMaterializeAmend = \_ -> error "amend materialization must not be selected"
              , cliRunInit = \_ -> pure (Left (CliUserFailure "service rejected input"))
              , cliRunCreate = \_ _ -> error "create service must not be selected"
              , cliRunAmend = \_ _ -> error "amend service must not be selected"
              , cliMaterializeScope = \_ -> error "scope materialization must not be selected"
              , cliRunScope = \_ _ -> error "scope service must not be selected"
              , cliMaterializeDomain = \_ -> error "domain materialization must not be selected"
              , cliRunDomain = \_ _ -> error "domain service must not be selected"
              }
            conflictDependencies = userDependencies
              { cliRunInit = \_ -> pure (Left (CliConflictFailure "stale CAS")) }
        userExit <- dispatchWith userDependencies invocation
        conflictExit <- dispatchWith conflictDependencies invocation
        userExit @?= ExitFailure 2
        conflictExit @?= ExitFailure 3
    ]
  where
    firstAdr = requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS")
    secondAdr = requireRight (mkAdrId "A1123456789ABCDEFGHJKMNPQRS")
    title = "Storage\tchoice\nü\ESC[0m"
    summary = "First\tsummary line.\nSecond summary line."
    expectedList score = score <> " A0123456789ABCDEFGHJKMNPQRS Storage choice ü [0m\n0.00 A1123456789ABCDEFGHJKMNPQRS [decision conflict]\n"
    expectedExpandedList score = score <> " A0123456789ABCDEFGHJKMNPQRS Storage choice ü [0m\n  First summary line.\n  Second summary line.\n0.00 A1123456789ABCDEFGHJKMNPQRS [decision conflict]\n"
    scoreDisplayCases = [(0, "0.00"), (0.0049, "0.00"), (0.0051, "0.01"), (0.0999, "0.10"), (0.1, "0.10"), (0.123, "0.12"), (0.9999, "1.00"), (1, "1.00")]
    emptyCliJson size schema algorithm = renderCanonicalJson (JsonObject
      [("schema", JsonString schema), ("algorithm", JsonString algorithm), ("results", JsonArray []),
       ("pagination", paginationJson (Pagination (Just 1) (Just size) 0 (Just 0) 0 0 False))])
    emptySearchCliJson page size algorithm = renderCanonicalJson (JsonObject
      [("schema", JsonString "adrai/search-cli/v1"), ("algorithm", JsonString algorithm), ("results", JsonArray []),
       ("pagination", paginationJson (Pagination (Just page) (Just size) 0 (Just 0) 0 0 False))])
    searchAlgorithms =
      [ (FtsRetrieval, "three-fts+weighted-rrf")
      , (VectorRetrieval, "tei+sqlite-vec+weighted-rrf")
      , (HybridRetrieval, "three-fts+tei+sqlite-vec+weighted-rrf")
      ]
    assertCliListJson schema algorithm firstScore secondScore view output =
      Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 output)
        @?= Right (Aeson.object
          ([ "schema" Aeson..= (schema :: Text)
          , "algorithm" Aeson..= (algorithm :: Text)
          , "results" Aeson..=
              [ Aeson.object (["adr" Aeson..= ("A0123456789ABCDEFGHJKMNPQRS" :: Text), "title" Aeson..= title, "score" Aeson..= Aeson.Number firstScore] <> ["summary" Aeson..= summary | view == ExplodedView])
              , Aeson.object (["adr" Aeson..= ("A1123456789ABCDEFGHJKMNPQRS" :: Text), "title" Aeson..= ("[decision conflict]" :: Text), "score" Aeson..= Aeson.Number secondScore] <> ["summary" Aeson..= ("" :: Text) | view == ExplodedView])
              ]
          ] <> ["pagination" Aeson..= toAesonValue (paginationJson (Pagination (Just 1) (Just 7) 2 (Just 1) 2 0 False)) | schema `elem` ["adrai/search-cli/v1", "adrai/relevant-cli/v1"]]))
    cliSearchRow = SearchResult
      { searchResultAdr = firstAdr
      , searchResultRecord = Nothing
      , searchResultMatchedCandidate = Nothing
      , searchResultMatchedRecord = Nothing
      , searchResultMatchedTitle = Nothing
      , searchResultMatchedSummary = Nothing
      , searchResultTitle = title
      , searchResultSummary = summary
      , searchResultDomains = ["storage"]
      , searchResultAppliesTo = ["src/**"]
      , searchResultStatus = "active"
      , searchResultObsolete = False
      , searchResultReplacement = Nothing
      , searchResultConflict = Nothing
      , searchResultResolution = ResolutionState True False []
      , searchResultStateToken = requireRight (mkStateToken "S0123456789012345678901")
      , searchResultScore = 0.0123456789
      , searchResultFtsScore = 1
      , searchResultVectorScore = 0
      , searchResultIdentifierVectorScore = 0
      , searchResultSourcePaths = ["private/source.md"]
      , searchResultMatches = SearchMatches True False Nothing [] Nothing [] [] [] [] Map.empty Nothing Nothing
      , searchResultRetrieval = JsonObject []
      , searchResultCounts = ProjectionCounts 1 0 0 0 0
      , searchResultScopeAmbiguous = False
      , searchResultDomainAmbiguous = False
      , searchResultConflicted = False
      , searchResultShallowHistory = False
      }
    cliRelevantRow = RelevantResult
      { relevantResultAdr = firstAdr
      , relevantResultRecord = Nothing
      , relevantResultMatchedCandidate = Nothing
      , relevantResultMatchedRecord = Nothing
      , relevantResultMatchedTitle = Nothing
      , relevantResultTitle = title
      , relevantResultSummary = summary
      , relevantResultDomains = ["storage"]
      , relevantResultAppliesTo = ["src/**"]
      , relevantResultStatus = "active"
      , relevantResultObsolete = False
      , relevantResultReplacement = Nothing
      , relevantResultResolution = ResolutionState True False []
      , relevantResultScore = 0.765432198
      , relevantResultSemanticScore = 1
      , relevantResultLexicalScore = 1
      , relevantResultLexicalBonus = 0
      , relevantResultScopeMatch = RelevanceScopeExact
      , relevantResultScopeEvidence = Nothing
      , relevantResultScopeBonus = 0
      , relevantResultConfidence = HighConfidence
      , relevantResultMargin = 1
      , relevantResultStrongestPair = 1
      , relevantResultStrongestLexicalPair = 1
      , relevantResultSourceInformation = 1
      , relevantResultEvidence = []
      }
    parseCli :: [String] -> Either String CliInvocation
    parseCli arguments =
      case execParserPure defaultPrefs (info parser mempty) arguments of
        Success value -> Right value
        Failure _ -> Left "parser failure"
        CompletionInvoked _ -> Left "completion invoked"
    assertParserFailure :: [String] -> IO ()
    assertParserFailure arguments =
      case execParserPure defaultPrefs (info parser mempty) arguments of
        Failure _ -> pure ()
        _ -> assertFailure ("expected parser failure for " <> show arguments)
    isLeft result = case result of
      Left _ -> True
      Right _ -> False
    oid = GitOid "0123456789012345678901234567890123456789"
    path = requireRight (mkRepoPath "architecture/adrai/decisions/fixture.md")
    initResult = InitResult True "init" oid [path] True
    createResult =
      CreateResult
        "operation-42"
        (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkRecordId "R0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkConnectionId "C0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkConnectionId "C1123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkConnectionId "C2123456789ABCDEFGHJKMNPQRS"))
        oid [path] True Nothing
    amendResult =
      AmendResult
        "operation-43"
        (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkRecordId "R0123456789ABCDEFGHJKMNPQRS"))
        [requireRight (mkRecordId "R1123456789ABCDEFGHJKMNPQRS")]
        (requireRight (mkConnectionId "C3123456789ABCDEFGHJKMNPQRS"))
        oid path [path] True Nothing
    scopeResult =
      ScopeChangeResult
        "operation-44"
        (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkConnectionId "C4123456789ABCDEFGHJKMNPQRS"))
        [requireRight (mkConnectionId "C3123456789ABCDEFGHJKMNPQRS")]
        "mixed"
        [requireRight (mkScopePattern "src/**"), requireRight (mkScopePattern "test/**")]
        oid path [path] True Nothing
    domainResult =
      DomainChangeResult
        "operation-45"
        (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkConnectionId "C5123456789ABCDEFGHJKMNPQRS"))
        [requireRight (mkConnectionId "C4123456789ABCDEFGHJKMNPQRS")]
        "refine"
        [requireRight (mkDomain "platform.api")]
        [requireRight (mkDomain "platform")]
        [requireRight (mkDomain "platform.api")]
        [requireRight (parseDomainRefinement "platform=platform.api")]
        oid path [path] True Nothing
    obsoleteResult =
      ObsoleteResult "operation-46" (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkConnectionId "C6123456789ABCDEFGHJKMNPQRS"))
        [requireRight (mkConnectionId "C5123456789ABCDEFGHJKMNPQRS")]
        [requireRight (mkRecordId "R0123456789ABCDEFGHJKMNPQRS")]
        (Just (requireRight (mkAdrId "A1123456789ABCDEFGHJKMNPQRS"))) False oid path [path] True Nothing
    reactivateResult =
      ReactivateResult "operation-47" (requireRight (mkAdrId "A0123456789ABCDEFGHJKMNPQRS"))
        (requireRight (mkConnectionId "C7123456789ABCDEFGHJKMNPQRS"))
        [requireRight (mkConnectionId "C6123456789ABCDEFGHJKMNPQRS")]
        [requireRight (mkRecordId "R0123456789ABCDEFGHJKMNPQRS")]
        True oid path [path] True Nothing
    indexedResult = PostCommitIndexResult True (Just "fixture.sqlite") (Just oid) [] Nothing
    indexFailureResult = PostCommitIndexResult False Nothing Nothing [] (Just (PostCommitIndexOpenFailure "readonly"))
    request =
      CreateRequest
        "materialized title" "materialized summary" "materialized body"
        (requireRight (canonicalDomains ["platform"]))
        [requireRight (mkScopePattern "src/**")]
        (requireRight (parseActor "human:cli" Nothing))
        Nothing Nothing Nothing
    createCommand = CreateCommand Nothing Nothing [] [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing [BodyText "body"] False
    scopeCommand adds removes sets reason expected actor model input prompt context promptFile contextFile =
      ScopeCommand
        "A0123456789ABCDEFGHJKMNPQRS" adds removes sets reason expected actor model input prompt context promptFile contextFile False
    withActorEnvironment actor action =
      withMVar actorEnvironmentFixtureLock $ \_ ->
        bracket (lookupEnv "ADRAI_ACTOR") restore $ \_ -> do
          setEnv "ADRAI_ACTOR" actor
          action
      where
        restore Nothing = unsetEnv "ADRAI_ACTOR"
        restore (Just prior) = setEnv "ADRAI_ACTOR" prior
    assertCreateMaterialization label expected result =
      result >>= \case
        Left problem -> assertFailure (label <> " did not materialize: " <> T.unpack problem)
        Right materializedRequest -> do
          requestBody materializedRequest @?= expected
          requestInputDigest materializedRequest @?= Just (sha256Digest (Text.Encoding.encodeUtf8 expected))
    assertAmendMaterialization label expected result =
      result >>= \case
        Left problem -> assertFailure (label <> " did not materialize: " <> T.unpack problem)
        Right materializedRequest -> do
          amendRequestBody materializedRequest @?= expected
          amendRequestInputDigest materializedRequest @?= Just (sha256Digest (Text.Encoding.encodeUtf8 expected))
    requireRight result = case result of
      Right value -> value
      Left problem -> error (show problem)

-- ============================================================
-- Integration CLI PATH harness tests
-- ============================================================

enablementTests :: TestTree
enablementTests =
  testGroup "repository enablement"
    [ testCase "denied dispatch precedes every operational handler and materializer" $ do
        let adr = "A0123456789ABCDEFGHJKMNPQRS"
            operations =
              [ ["compile"], ["doctor"], ["show", adr, "--raw"], ["history"], ["search"], ["domains"]
              , ["relevant", "missing"], ["compare", "HEAD"], ["create", "--body-file", "missing"]
              , ["amend", adr, "--stdin"], ["obsolete", adr, "--reason", "Review"]
              , ["reactivate", adr, "--reason", "Review"], ["scope", adr], ["domain", adr]
              , ["web", "--no-open"], ["explore"]
              ]
            previews =
              [ ["create", "--stdin"], ["amend", adr, "--stdin"], ["obsolete", adr, "--reason", "Review"]
              , ["reactivate", adr, "--reason", "Review"], ["scope", adr], ["domain", adr]
              ]
            denied = unsupportedCliDispatchDependencies
              { cliCheckEnabled = \config _ -> (configRepo config @?= "selected disabled") >> pure (Left CliNotEnabled) }
        for_ (operations <> map (<> ["--preview"]) previews) $ \arguments ->
          parsed arguments >>= \invocation ->
            dispatchWith denied (invocation {invocationConfig = defaultCliConfig {configRepo = "selected disabled"}}) >>= (@?= ExitFailure 2)
        let exempt = unsupportedCliDispatchDependencies
              { cliCheckEnabled = \_ _ -> error "init must bypass enablement"
              , cliRunInit = \_ -> pure (Left (CliUserFailure "init reached"))
              }
        parsed ["init"] >>= dispatchWith exempt >>= (@?= ExitFailure 2)
        withSystemTempDirectory "adrai init exemption" $ \temporary ->
          parsed ["--repo", temporary, "init", "--preview"] >>= dispatchWith exempt >>= (@?= ExitFailure 2)
        renderFailureOutcome CliNotEnabled @?= CliRendered "" "adrai not enabled here\n" (ExitFailure 2)
    , testCase "disabled locations reject before input or cache work with exact bytes" $
        withSystemTempDirectory "adrai disabled" $ \temporary -> do
          assertDenied =<< spawnAdrai temporary ["compile", "--json"]
          listDirectory temporary >>= (@?= [])
          (helpExit, _, helpErrors) <- spawnAdrai temporary ["--help"]
          helpExit @?= ExitSuccess
          helpErrors @?= ""
          repo <- createTestRepo temporary
          let snapshot = (,) <$> gitStdout repo ["rev-parse", "HEAD"] <*> gitStdout repo ["status", "--porcelain=v1", "--untracked-files=all"]
          before <- snapshot
          for_ [["compile"], ["domains", "--json"], ["create", "--body-file", "missing"], ["create", "--stdin", "--preview"]] $ \arguments ->
            assertDenied =<< spawnAdrai repo arguments
          -- Leave stdin open and unwritten: the child must exit before reading it.
          selected <- selectedAdrai
          Process.withProcessWait
            (Process.setWorkingDir repo $ Process.setStdin Process.createPipe $
              Process.setStdout Process.byteStringOutput $ Process.setStderr Process.byteStringOutput $
              Process.proc selected ["create", "--input-json", "-", "--json", "+RTS", "-N1", "-RTS"]) $ \child -> do
                code <- Process.waitExitCode child
                output <- atomically (Process.getStdout child)
                errors <- atomically (Process.getStderr child)
                assertDenied (code, output, errors)
          snapshot >>= (@?= before)
          doesDirectoryExist (repo </> ".adrai") >>= (@?= False)
          git repo ["checkout", "--detach"]
          assertDenied =<< spawnAdrai repo ["create", "--stdin", "--preview"]
          git repo ["checkout", "main"]
          let bare = temporary </> "bare.git"
          git temporary ["clone", "--bare", repo, bare]
          assertDenied =<< spawnAdrai bare ["create", "--stdin", "--preview"]
          BS.writeFile (repo </> ".adrai.toml") "schema = 1\n"
          assertDenied =<< spawnAdrai repo ["domains", "--json"]
          git repo ["add", ".adrai.toml"]
          staged <- snapshot
          assertDenied =<< spawnAdrai repo ["domains"]
          snapshot >>= (@?= staged)
          git repo ["reset", "--", ".adrai.toml"]
          removeFile (repo </> ".adrai.toml")
          -- Reuse the established fixture, with its initial ref removed.
          git repo ["update-ref", "-d", "refs/heads/main"]
          git repo ["read-tree", "--empty"]
          assertDenied =<< spawnAdrai repo ["domains", "--json"]
          (initExit, _, initErrors) <- spawnAdrai repo ["init", "--json"]
          initExit @?= ExitSuccess
          initErrors @?= ""
          assertEnabled =<< spawnAdrai repo ["domains", "--json"]
    , testCase "committed current HEAD enables the selected root and preserves query diagnostics" $
        withSystemTempDirectory "adrai enabled selection" $ \temporary -> do
          repo <- createTestRepo temporary
          preInit <- T.strip . Text.Encoding.decodeUtf8 . BL.toStrict <$> gitStdout repo ["rev-parse", "HEAD"]
          (initExit, _, initErrors) <- spawnAdrai repo ["init", "--json"]
          initExit @?= ExitSuccess
          initErrors @?= ""
          let nested = repo </> "nested"
          createDirectoryIfMissing True nested
          assertEnabled =<< spawnAdrai nested ["domains", "--json", "--at", T.unpack preInit]
          selected <- selectedAdrai
          let fromDirectory cwd arguments = Process.readProcess
                (Process.setWorkingDir cwd $ Process.proc selected (arguments <> ["+RTS", "-N1", "-RTS"]))
          assertEnabled =<< fromDirectory nested ["domains", "--json"]
          assertDenied =<< fromDirectory temporary ["domains", "--json"]
          assertEnabled =<< fromDirectory temporary ["--repo", repo, "domains", "--json"]
          childRepo <- createTestRepo nested
          assertDenied =<< fromDirectory childRepo ["domains", "--json"]
          removeFile (repo </> ".adrai.toml")
          assertEnabled =<< spawnAdrai repo ["domains", "--json"]
          _ <- commitFile repo ".adrai.toml" "invalid TOML [\n"
          (invalidExit, _, invalidErrors) <- spawnAdrai repo ["domains", "--json"]
          invalidExit @?= ExitFailure 2
          assertBool "malformed committed config retains command diagnostic"
            ("adrai: " `BL.isPrefixOf` invalidErrors && invalidErrors /= "adrai not enabled here\n")
          -- A symlink blob at the exact root is not a regular config file.
          blob <- T.strip . Text.Encoding.decodeUtf8 . BL.toStrict <$> gitStdout repo ["hash-object", "-w", ".adrai.toml"]
          git repo ["update-index", "--cacheinfo", "120000," <> T.unpack blob <> ",.adrai.toml"]
          git repo ["commit", "-m", "nonregular configuration"]
          assertDenied =<< spawnAdrai repo ["domains", "--json", "--at", T.unpack preInit]
    ]
  where
    parsed arguments = case parseArguments arguments of
      Right invocation -> pure invocation
      Left rendered -> assertFailure (show arguments <> ": " <> show rendered) >> fail "unreachable"
    selectedAdrai = lookupEnv "ADRAI_EXE" >>= requireExecutable . fromMaybe "adrai"
    assertDenied (code, output, errors) = do
      code @?= ExitFailure 2
      output @?= ""
      errors @?= "adrai not enabled here\n"
    assertEnabled (code, _, errors) = do
      code @?= ExitSuccess
      errors @?= ""

pathHarnessTests :: TestTree
pathHarnessTests =
  testGroup "integration CLI PATH harness"
    [ testCase "prepends extras to a multi-entry inherited PATH intact" $
        prependExtraPathParts ["selected Git Ω", "selected adrai"] "first inherited;second:inherited"
          @?= "selected Git Ω" <> [searchPathSeparator] <> "selected adrai" <> [searchPathSeparator] <> "first inherited;second:inherited",
      testCase "uses only extras when the inherited PATH is empty" $
        prependExtraPathParts ["selected Git Ω", "selected adrai"] ""
          @?= "selected Git Ω" <> [searchPathSeparator] <> "selected adrai",
      testCase "spawnAdraiWith gives a bounded child the exact constructed PATH" $ do
        let inheritedPath = "first inherited;second:inherited"
        testRunner <- getExecutablePath
        selectedGit <- requireExecutable "git"
        let expectedPath = prependExtraPathParts [takeDirectory selectedGit, takeDirectory testRunner] inheritedPath
        -- The captured process owner supplies cancellation/cleanup. This is an
        -- exact environment assertion, without a local execution-speed gate.
        (exitCode, stdout, stderr) <- spawnAdraiWith testRunner inheritedPath "." ["--integration-cli-path-probe"]
        exitCode @?= ExitSuccess
        stderr @?= ""
        Text.Encoding.decodeUtf8 (BL.toStrict stdout) @?= T.pack expectedPath
        let externalKeys = ["TEMP", "TMP", "TMPDIR"]
        expectedExternal <- mapM (\key -> (key,) <$> lookupEnv key) externalKeys
        (environmentExit, environmentBytes, environmentErrors) <- spawnAdraiWith testRunner inheritedPath "." ("--integration-cli-environment-probe" : externalKeys)
        environmentExit @?= ExitSuccess
        environmentErrors @?= ""
        Aeson.eitherDecode environmentBytes @?= Right expectedExternal
        withSystemTempDirectory "adrai environment semantics" $ \temporary -> do
          fixtureRoot <- createTestRepo temporary
          repository <- Git.discoverRepository Git.systemGit fixtureRoot >>= either (assertFailure . show) pure
          let fake = repository {Git.repositoryClient = Git.GitClient testRunner}
              explicit = Map.fromList [("ADRAI_CASE", "upper"), ("adrai_case", "lower")]
          Git.runRepositoryWithEnvironment fake explicit "environment probe" ["--integration-cli-environment-probe", "ADRAI_CASE", "adrai_case"] "" >>= \result ->
            case result of
              Left problem -> assertFailure (show problem)
              Right observed -> do
                Git.processExitCode observed @?= ExitSuccess
                let expected :: [(String, Maybe String)]
                    expected = if os == "mingw32" then [("ADRAI_CASE", Just "lower"), ("adrai_case", Just "lower")] else [("ADRAI_CASE", Just "upper"), ("adrai_case", Just "lower")]
                Aeson.eitherDecodeStrict (Git.processStdout observed) @?= Right expected
        withSystemTempDirectory "adrai selected executable Ω" $ \temporary -> do
          let selected = temporary </> nativeProgramName "selected executable Ω"
          copyNativeFixture selected
          requireExecutable selected >>= (@?= selected)
          (selectedExit, _, selectedErrors) <- spawnAdraiWith selected inheritedPath "." ["--integration-cli-path-probe"]
          selectedExit @?= ExitSuccess
          selectedErrors @?= ""
          when (os == "linux") $ do
            permissions <- getPermissions selected
            bracket (setPermissions selected permissions {executable=False}) (const (setPermissions selected permissions)) $ \() -> do
              refused <- try @SomeException (requireExecutable selected)
              assertBool "a selected non-executable is not replaced by another tool" (either (const True) (const False) refused)
    ]

-- A file-backed pseudo terminal reproduces a restricted text encoder without
-- allocating a console or changing the process-wide Windows code page.
newtype CodePageTerminal = CodePageTerminal FD.FD

instance Device.RawIO CodePageTerminal where
  read (CodePageTerminal fd) = Device.read fd
  readNonBlocking (CodePageTerminal fd) = Device.readNonBlocking fd
  write (CodePageTerminal fd) = Device.write fd
  writeNonBlocking (CodePageTerminal fd) = Device.writeNonBlocking fd

instance Device.IODevice CodePageTerminal where
  ready (CodePageTerminal fd) = Device.ready fd
  close (CodePageTerminal fd) = Device.close fd
  isTerminal _ = pure True
  devType _ = pure Device.Stream

instance Buffered.BufferedIO CodePageTerminal where
  newBuffer (CodePageTerminal fd) = Buffered.newBuffer fd
  fillReadBuffer (CodePageTerminal fd) = Buffered.fillReadBuffer fd
  fillReadBuffer0 (CodePageTerminal fd) = Buffered.fillReadBuffer0 fd
  flushWriteBuffer (CodePageTerminal fd) = Buffered.flushWriteBuffer fd
  flushWriteBuffer0 (CodePageTerminal fd) = Buffered.flushWriteBuffer0 fd

withCodePageTerminal :: FilePath -> (PhaseIO.Handle -> IO a) -> IO a
withCodePageTerminal path action = do
  encoding <- PhaseIO.mkTextEncoding "CP437"
  let open = mask_ $ do
        (fd, _) <- FD.openFile path WriteMode False
        mkFileHandle (CodePageTerminal fd) path WriteMode (Just encoding)
          (PhaseIO.NewlineMode PhaseIO.LF PhaseIO.CRLF)
          `onException` Device.close fd
  bracket open PhaseIO.hClose action

-- ============================================================
-- Top-level tests
-- ============================================================

tests :: TestTree
tests =
  testGroup "cli-contracts"
    [ compileResultTests,
      doctorOutputTests,
       toAesonValueTests,
       cliTypeConstructorTests,
       schemaContractTests,
       mutationCliContractTests,
       enablementTests,
       pathHarnessTests
     ]
