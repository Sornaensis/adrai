{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Revision-pinned, placement-free decision reads over the committed graph.
module Adrai.Service.DecisionRead
  ( DecisionReadRequest (..),
    DecisionReadScope (..),
    DecisionReadPhase (..),
    DecisionReadFailure (..),
    DecisionReadResult,
    runDecisionRead,
    runDecisionReadWithPhase,
    decisionReadJson,
    decisionReadFailureJson,
  )
where

import Adrai.Compiler.Snapshot
  ( CompilerDiagnostic (..),
    analyzedHistoryComplete,
    analyzeRepositorySnapshot,
    compilerDiagnosticCodeText,
    gateAnalyzedRepositorySnapshot,
    parsedReducedReduction,
  )
import Adrai.Format.Document
  ( AppliesToPayload (..),
    ConnectionPayload (..),
    ConnectionRecord (..),
    DecisionRecord (..),
    StatusState (..),
  )
import Adrai.Format.Json (JsonValue (..), object)
import Adrai.Git
  ( GitError,
    GitFileMode (..),
    GitOid,
    GitTreeEntry (..),
    discoverRepository,
    gitOidText,
    mkRevisionSpec,
    pinnedReadGit,
    rejectPromisorRepository,
  )
import Adrai.Graph
  ( AdrConflict (..),
    AxisResolution (..),
    GraphReduction (..),
    ReducedAdr (..),
    ReducedStatus (..),
    classifyAdrConflict,
  )
import Adrai.Pagination
  ( PageRequest (..),
    Pagination (..),
    paginate,
    paginationJson,
    unpagedPagination,
    validatePage,
  )
import Adrai.Repository
  ( RawRepositoryConfigObservation (..),
    RawRepositorySnapshotObservation (..),
    RepositorySnapshotError,
    ResolvedRepositoryRevision (..),
    observeRawRepositorySnapshotAt,
    resolveRepositoryRevision,
  )
import Adrai.Scope (ScopePattern, scopeMatches, scopePatternText)
import Adrai.Types (AdrId, RepoPath, adrIdText, recordIdText, repoPathText)
import Data.Bifunctor (first)
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text

data DecisionReadScope
  = DecisionReadRepoWide
  | DecisionReadFiles (NonEmpty RepoPath)
  deriving (Eq, Show)

data DecisionReadRequest = DecisionReadRequest
  { decisionReadRevision :: Text,
    decisionReadScope :: DecisionReadScope,
    decisionReadIncludeObsolete :: Bool,
    decisionReadPage :: Maybe PageRequest
  }
  deriving (Eq, Show)

-- | Optional caller instrumentation. The CLI uses an inert observer.
data DecisionReadPhase
  = DecisionReadDiscovery
  | DecisionReadRevisionResolution
  | DecisionReadSnapshotObservation
  | DecisionReadSnapshotAnalysis
  | DecisionReadProjection
  deriving (Eq, Show)

data DecisionReadFailure
  = DecisionReadInvalidRequest Text
  | DecisionReadRepository GitError
  | DecisionReadUnavailable Text
  | DecisionReadSnapshot RepositorySnapshotError
  | DecisionReadNotEnabled
  | DecisionReadInvalidConfig
  | DecisionReadIncompleteHistory
  | DecisionReadIntegrity [CompilerDiagnostic]
  | DecisionReadInconsistent AdrId
  | DecisionReadConflict AdrConflict
  deriving (Eq, Show)

data DecisionReadRow = DecisionReadRow
  { rowDecision :: DecisionRecord,
    rowStatus :: ReducedStatus,
    rowScopes :: [ScopePattern],
    rowMatchedPaths :: [RepoPath]
  }
  deriving (Eq, Show)

data DecisionReadResult = DecisionReadResult
  { resultRevision :: GitOid,
    resultScope :: DecisionReadScope,
    resultIncludeObsolete :: Bool,
    resultPagination :: Pagination,
    resultRows :: [DecisionReadRow]
  }
  deriving (Eq, Show)

runDecisionRead :: FilePath -> DecisionReadRequest -> IO (Either DecisionReadFailure DecisionReadResult)
runDecisionRead = runDecisionReadWithPhase (const (pure ()))

runDecisionReadWithPhase :: (DecisionReadPhase -> IO ()) -> FilePath -> DecisionReadRequest -> IO (Either DecisionReadFailure DecisionReadResult)
runDecisionReadWithPhase phase root request =
  case validateRequest of
    Left problem -> pure (Left problem)
    Right spec -> do
      phase DecisionReadDiscovery
      discovered <- discoverRepository pinnedReadGit root
      case discovered of
        Left problem -> pure (Left (DecisionReadRepository problem))
        Right repository -> do
          admitted <- rejectPromisorRepository "pinned decision read" repository
          case admitted of
            Left problem -> pure (Left (DecisionReadUnavailable problem))
            Right () -> do
              phase DecisionReadRevisionResolution
              resolved <- resolveRepositoryRevision repository spec
              either (pure . Left . DecisionReadSnapshot) readSnapshot resolved
  where
    validateRequest = do
      mapM_ validatePageRequest (decisionReadPage request)
      first (DecisionReadInvalidRequest . showText) (mkRevisionSpec (decisionReadRevision request))
    validatePageRequest page
      | pageRequestSize page < 1 || pageRequestSize page > 1000 = Left (DecisionReadInvalidRequest "page size must be between 1 and 1000")
      | otherwise = first (DecisionReadInvalidRequest . showText) (validatePage (pageRequestPage page))
    readSnapshot revision = do
      phase DecisionReadSnapshotObservation
      observed <- observeRawRepositorySnapshotAt revision
      case first DecisionReadSnapshot observed >>= requireCommittedConfig of
        Left problem -> pure (Left problem)
        Right raw -> do
          phase DecisionReadSnapshotAnalysis
          analyzed <- analyzeRepositorySnapshot raw
          case first DecisionReadSnapshot analyzed >>= requireCompleteAnalysis of
            Left problem -> pure (Left problem)
            Right complete -> do
              phase DecisionReadProjection
              pure (projectDecisions request (resolvedCommitOid revision) (parsedReducedReduction complete))

    requireCommittedConfig raw =
      case rawRepositoryConfigEntry (rawRepositorySnapshotConfig raw) of
        Nothing -> Left DecisionReadNotEnabled
        Just entry
          | gitTreeMode entry `elem` [GitRegularFile, GitExecutableFile] -> Right raw
          | otherwise -> Left DecisionReadInvalidConfig
    requireCompleteAnalysis analyzed
      | analyzedHistoryComplete analyzed = first DecisionReadIntegrity (gateAnalyzedRepositorySnapshot analyzed)
      | otherwise = case gateAnalyzedRepositorySnapshot analyzed of
          Left diagnostics -> Left (DecisionReadIntegrity diagnostics)
          Right _ -> Left DecisionReadIncompleteHistory

projectDecisions :: DecisionReadRequest -> GitOid -> GraphReduction -> Either DecisionReadFailure DecisionReadResult
projectDecisions request revision reduction = do
  -- Validate the whole scoped result, including rows beyond this page.
  rows <- catMaybes <$> traverse (selectDecision scope includeObsolete) ordered
  (selected, pagination) <- case decisionReadPage request of
    Nothing -> pure (rows, unpagedPagination (length rows))
    Just page -> do
      paged@(_, details) <- first (DecisionReadInvalidRequest . showText) (paginate (pageRequestPage page) (pageRequestSize page) rows)
      if pageRequestPage page > toInteger (max 1 (maybe 0 id (paginationTotalPages details)))
        then Left (DecisionReadInvalidRequest "page is outside the scoped result")
        else Right paged
  pure (DecisionReadResult revision scope includeObsolete pagination selected)
  where
    ordered = sortOn reducedAdrId (graphReductionAdrs reduction)
    includeObsolete = decisionReadIncludeObsolete request
    scope = case decisionReadScope request of
      DecisionReadRepoWide -> DecisionReadRepoWide
      DecisionReadFiles paths -> DecisionReadFiles (NonEmpty.nub (NonEmpty.sort paths))

selectDecision :: DecisionReadScope -> Bool -> ReducedAdr -> Either DecisionReadFailure (Maybe DecisionReadRow)
selectDecision scope includeObsolete reduced = do
  -- A resolved obsolete ADR is outside the default result even when a
  -- different axis has competing heads, as in the existing browse filter.
  case axisResolutionEffective (reducedStatusAxis reduced) of
    Just status | reducedStatusState status == StatusObsolete && not includeObsolete -> Right Nothing
    _ -> selectApplicable
  where
    selectApplicable = do
      candidates <- case axisResolutionHeads scopeAxis of
        [] -> Left inconsistent
        [_] -> Right (axisResolutionEffective scopeAxis)
        heads -> concat <$> traverse scopeForHead heads
      let matched = case scope of
            DecisionReadRepoWide -> []
            DecisionReadFiles paths ->
              filter (\path -> any (`scopeMatches` path) candidates) (NonEmpty.toList paths)
          applies = case scope of
            DecisionReadRepoWide -> any ((== "**") . scopePatternText) candidates
            DecisionReadFiles _ -> not (null matched)
      if applies
        then case classifyAdrConflict reduced of
          Just conflict -> Left (DecisionReadConflict conflict)
          Nothing -> do
            decision <- require (axisResolutionEffective (reducedDecisionAxis reduced))
            status <- require (axisResolutionEffective (reducedStatusAxis reduced))
            Right (Just (DecisionReadRow decision status (axisResolutionEffective scopeAxis) matched))
        else Right Nothing
    scopeAxis = reducedScopeAxis reduced
    inconsistent = DecisionReadInconsistent (reducedAdrId reduced)
    require = maybe (Left inconsistent) Right
    scopeForHead headId =
      case connectionPayload <$> find ((== headId) . connectionRecordId) (reducedScopeHistory reduced) of
        Just (AppliesToConnection payload) -> Right (appliesToEffective payload)
        _ -> Left inconsistent

decisionReadJson :: DecisionReadResult -> JsonValue
decisionReadJson result =
  object
    [ ("schema", JsonString "adrai/decision-read/v1"),
      ("as_of", revision),
      ("scope", scope),
      ("include_obsolete", includeObsolete),
      ("complete", JsonBool (not (paginationHasNext pagination))),
      ("pagination", paginationJson pagination),
      ("next", continuation),
      ("decisions", JsonArray (map decisionRowJson (resultRows result)))
    ]
  where
    revision = JsonString (gitOidText (resultRevision result))
    scope = decisionReadScopeJson (resultScope result)
    includeObsolete = JsonBool (resultIncludeObsolete result)
    pagination = resultPagination result
    continuation = case (paginationHasNext pagination, paginationPage pagination, paginationPageSize pagination) of
      (True, Just page, Just limit) ->
        object
          [ ("at", revision),
            ("scope", scope),
            ("include_obsolete", includeObsolete),
            ("page", JsonNumber (toInteger page + 1)),
            ("limit", JsonNumber (toInteger limit))
          ]
      _ -> JsonNull

decisionReadScopeJson :: DecisionReadScope -> JsonValue
decisionReadScopeJson DecisionReadRepoWide =
  object [("kind", JsonString "repo-wide"), ("pattern", JsonString "**")]
decisionReadScopeJson (DecisionReadFiles paths) =
  object [("kind", JsonString "files"), ("paths", textArray (map repoPathText (NonEmpty.toList paths)))]

decisionRowJson :: DecisionReadRow -> JsonValue
decisionRowJson row =
  object
    [ ("adr", JsonString (adrIdText (decisionAdr decision))),
      ("record", JsonString (recordIdText (decisionRecord decision))),
      ("body", JsonString (Text.strip (decisionBody decision))),
      ("status", JsonString (case reducedStatusState status of StatusActive -> "active"; StatusObsolete -> "obsolete")),
      ("replacement", maybe JsonNull (JsonString . adrIdText) (reducedStatusReplacement status)),
      ("applies_to", textArray (map scopePatternText (rowScopes row))),
      ("matched_paths", textArray (map repoPathText (rowMatchedPaths row)))
    ]
  where
    decision = rowDecision row
    status = rowStatus row

decisionReadFailureJson :: DecisionReadFailure -> JsonValue
decisionReadFailureJson problem =
  object
    [ ("schema", JsonString "adrai/decision-read-error/v1"),
      ("error", object (("code", JsonString code) : ("message", JsonString message) : details))
    ]
  where
    (code, message, details) = case problem of
      DecisionReadInvalidRequest cause -> ("invalid_request", cause, [])
      DecisionReadRepository cause -> ("repository_unavailable", showText cause, [])
      DecisionReadUnavailable cause -> ("authority_unavailable", cause, [])
      DecisionReadSnapshot cause -> ("snapshot_unavailable", showText cause, [])
      DecisionReadNotEnabled -> ("not_enabled_at_revision", "ADRAI is not enabled at the pinned revision", [])
      DecisionReadInvalidConfig -> ("invalid_config", "the pinned .adrai.toml must be a regular Git blob", [])
      DecisionReadIncompleteHistory -> ("incomplete_history", "reachable history is shallow; append-only coverage is incomplete", [])
      DecisionReadIntegrity diagnostics -> ("integrity_failure", "the pinned snapshot failed source-integrity validation", [("diagnostics", JsonArray (map diagnosticJson diagnostics))])
      DecisionReadInconsistent adr -> ("inconsistent_authority", "the pinned snapshot did not determine scope, body or status", [("adr", JsonString (adrIdText adr))])
      DecisionReadConflict conflict ->
        ( "semantic_conflict",
          "a potentially applicable ADR has competing semantic state",
          [ ("adr", JsonString (adrIdText (adrConflictAdr conflict))),
            ("conflicts", textArray (adrConflictSummaries conflict))
          ]
        )
    diagnosticJson diagnostic =
      object
        [ ("code", JsonString (compilerDiagnosticCodeText (compilerDiagnosticCode diagnostic))),
          ("message", JsonString (compilerDiagnosticMessage diagnostic))
        ]

textArray :: [Text] -> JsonValue
textArray = JsonArray . map JsonString

showText :: Show value => value -> Text
showText = Text.pack . show
