{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : PostgREST.MainTx
-- Description : PostgREST transaction executor
--
-- This module parametrizes, prepares, executes SQL queries and decodes their results.
module PostgREST.MainTx
  ( MainTx (..)
  , DbResult (..)
  , ResultSet (..)
  , mainTx
  , runMainTx
  )
where

import Control.Lens ((^?))
import Protolude hiding (Handler)

import Data.Aeson.Lens qualified as L
import Data.ByteString qualified as BS hiding (break)
import Data.ByteString.Char8 qualified as BS
import Data.HashMap.Strict qualified as HM
import Data.Set qualified as S

import Hasql.Pool (UsageError (SessionUsageError))
import Hasql.StatementRunner (StatementRunner (..))
import Hasql.Transaction.Sessions
  ( TxEnd (..)
  , transactionPipelined
  , transactionPipelinedStaticEnd
  , transactionSequential
  )
import PostgREST.ApiRequest.Preferences
  ( PreferCount (..)
  , PreferHandling (..)
  , PreferMaxAffected (..)
  , PreferTransaction (..)
  , Preferences (..)
  )
import PostgREST.ApiRequest.Types (Mutation (..))
import PostgREST.Auth.Types (AuthResult (..))
import PostgREST.Catalog.Identifiers (QualifiedIdentifier (..))
import PostgREST.Catalog.Routine (Routine (..), RoutineMap)
import PostgREST.Catalog.Table (TablesMap)
import PostgREST.Config (AppConfig (..), OpenAPIMode (..))
import PostgREST.Error (Error)
import PostgREST.MediaType (MediaType (..))
import PostgREST.Plan
  ( ActionPlan (..)
  , CrudPlan (..)
  , DbActionPlan (..)
  , InfoPlan (..)
  , InspectPlan (..)
  )
import PostgREST.Query (MainQuery (..))

import Hasql.Decoders qualified as HD
import Hasql.DynamicStatements.Statement qualified as SQL
import Hasql.Helpers qualified as HH
import Hasql.Session qualified as SQL (Session)
import Hasql.Transaction.Sessions qualified as SQL (IsolationLevel (..), Mode (..))
import PostgREST.Error qualified as Error
import PostgREST.SchemaCache qualified as SchemaCache

data MainTx
  = DbTx (SQL.Session (Either Error DbResult))
  | NoDbTx DbResult

data DbResult
  = DbCrudResult CrudPlan ResultSet
  | DbPlanResult MediaType BS.ByteString
  | MaybeDbResult InspectPlan (Maybe (TablesMap, RoutineMap, Maybe Text))
  | NoDbResult InfoPlan

-- | Standard result set format used for the mqMain query
data ResultSet
  = RSStandard
  { -- | count of all the table rows
    rsTableTotal :: Maybe Int64,
    -- | count of the query rows
    rsQueryTotal :: Int64,
    -- | The Location header(only used for inserts) is represented as a list of strings containing
    -- variable bindings like @"k1=eq.42"@, or the empty list if there is no location header.
    rsLocation :: [(BS.ByteString, BS.ByteString)],
    -- | the aggregated body of the query
    rsBody :: BS.ByteString,
    -- | the HTTP headers to be added to the response
    rsGucHeaders :: Maybe BS.ByteString,
    -- | the HTTP status to be added to the response
    rsGucStatus :: Maybe Text,
    -- | the number of rows inserted (Only used for upserts)
    rsInserted :: Maybe Int64
  }

-- | The result set a query that matched no row yields.
emptyResultSet :: Maybe Int64 -> ResultSet
emptyResultSet tableTotal = RSStandard tableTotal 0 mempty mempty Nothing Nothing Nothing

-- | The point at which a requested rollback takes effect, decides whether deferred
-- constraints are checked before the abort.
data ResultStep
  = FailWhen (ResultSet -> Maybe Error)
  | MaybeRollback

-- | Interprets a plan's steps: the request's error if any, and how the transaction ends
-- A failed check aborts, which is what 'SQL.condemn' used to do at each of these places
applySteps :: Bool -> [ResultStep] -> ResultSet -> (Maybe Error, TxEnd)
applySteps wantRollback steps resultSet = go TxCommit steps
  where
    go end [] = (Nothing, end)
    go end (MaybeRollback : rest)
      | wantRollback = go (TxAbort True) rest
      | otherwise = go end rest
    go end (FailWhen failsWhen : rest) = case failsWhen resultSet of
      Just err -> (Just err, abort end)
      Nothing -> go end rest
    abort (TxAbort checkDeferred) = TxAbort checkDeferred
    abort TxCommit = TxAbort False

-- | The steps a plan applies after its main statement, in order. A check is only
-- included when the request can actually trip it, so a request with default
-- preferences carries none -- which is what lets its terminator ride along in the
-- pipeline.
resultSteps :: DbActionPlan -> Preferences -> [ResultStep]
resultSteps (MayUseDb _) _ = []
resultSteps (DbCrud True _) _ = [MaybeRollback]
resultSteps (DbCrud _ plan) Preferences{..} = case plan of
  WrappedReadPlan{pMedia} -> singular pMedia ++ [MaybeRollback]
  MutateReadPlan{pMedia, mrMutation} -> case mrMutation of
    MutationCreate -> singular pMedia ++ [MaybeRollback]
    MutationUpdate -> singular pMedia ++ maxAffected ++ [MaybeRollback]
    MutationSingleUpsert -> [FailWhen matchingPk, MaybeRollback]
    MutationDelete -> singular pMedia ++ maxAffected ++ [MaybeRollback]
  CallReadPlan{pMedia} -> MaybeRollback : singular pMedia ++ maxAffected
  where
    -- Fail a response if a single JSON object was requested and not exactly one
    -- was found.
    singular mediaType
      | mediaType `elem` [MTVndSingularJSON True, MTVndSingularJSON False] = [FailWhen notSingular]
      | otherwise = []
    notSingular RSStandard{rsQueryTotal = queryTotal}
      | queryTotal /= 1 = Just . Error.ApiRequestErr . Error.SingularityError $ toInteger queryTotal
      | otherwise = Nothing

    maxAffected = case (preferMaxAffected, preferHandling) of
      (Just (PreferMaxAffected n), Just Strict) -> [FailWhen $ exceedsMaxAffected n]
      _ -> []
    exceedsMaxAffected n RSStandard{rsQueryTotal = queryTotal}
      | queryTotal > n = Just . Error.ApiRequestErr . Error.MaxAffectedViolationError $ toInteger queryTotal
      | otherwise = Nothing

    -- Makes sure the querystring pk matches the payload pk
    -- e.g. PUT /items?id=eq.1 { "id" : 1, .. } is accepted,
    -- PUT /items?id=eq.14 { "id" : 2, .. } is rejected.
    -- If this condition is not satisfied then nothing is inserted,
    -- check the WHERE for INSERT in QueryBuilder.hs to see how it's done
    matchingPk RSStandard{rsQueryTotal = queryTotal}
      | queryTotal /= 1 = Just $ Error.ApiRequestErr Error.PutMatchingPkError
      | otherwise = Nothing

-- | Whether the request asked for the transaction to be rolled back.
rollbackRequested :: AppConfig -> Preferences -> Bool
rollbackRequested AppConfig{configDbTxRollbackAll} Preferences{..} =
  shouldRollback || (configDbTxRollbackAll && not shouldCommit)
  where
    shouldCommit = preferTransaction == Just Commit
    shouldRollback = preferTransaction == Just Rollback

-- | Runs the main transaction inside a larger session (e.g. after loading the schema cache).
-- A database failure is returned rather than thrown, in the same shape 'usePool' returns,
-- so the caller can still report the query and handle errors like the regular path.
runMainTx :: (UsageError -> Error) -> MainTx -> SQL.Session (Either Error DbResult)
runMainTx _ (NoDbTx r) = pure (Right r)
runMainTx toErr (DbTx s) = s `catchError` (pure . Left . toErr . SessionUsageError)

mainTx :: MainQuery -> AppConfig -> AuthResult -> Preferences -> ActionPlan -> MainTx
mainTx _ _ _ _ (NoDb x) = NoDbTx $ NoDbResult x
mainTx genQ conf@AppConfig{configDbPipelineMode} AuthResult{authRole} preferences (Db plan) =
  DbTx $
    if configDbPipelineMode then
      if terminatorIsStatic then
        transactionPipelinedStaticEnd isoLvl txMode staticEnd (fst <$> body)
      else
        transactionPipelined isoLvl txMode body
    else
      transactionSequential isoLvl txMode body
  where
    txMode = planTxMode plan
    isoLvl = planIsoLvl conf authRole plan
    steps = resultSteps plan preferences
    wantRollback = rollbackRequested conf preferences

    body :: (StatementRunner t) => t (Either Error DbResult, TxEnd)
    body = dbBody genQ plan conf preferences steps wantRollback

    -- The terminator can share the batch whenever the choice between COMMIT and
    -- ABORT cannot depend on a result, which is exactly when no check inspects the
    -- result set. That is what puts an ordinary request on a single round trip; a
    -- PUT, singular JSON, and a strict max-affected preference pay a second one.
    -- READ ONLY does not widen this. A read-only transaction still admits effects
    -- whose visibility depends on the terminator -- NOTIFY is permitted in one and
    -- delivered only on COMMIT, and so is a write to a temporary table already on
    -- the connection -- so a failed check must abort there too, exactly as
    -- upstream's SQL.condemn did.
    terminatorIsStatic = not (any inspectsResult steps)
    inspectsResult (FailWhen _) = True
    inspectsResult MaybeRollback = False

    -- Read from applySteps like the dynamic path does, so the two cannot disagree:
    -- a plan with no MaybeRollback step commits even when a rollback was requested.
    -- Being static means no FailWhen present, so the result set here is never inspected.
    staticEnd = snd $ applySteps wantRollback steps (emptyResultSet Nothing)

planTxMode :: DbActionPlan -> SQL.Mode
planTxMode (DbCrud _ x) = pTxMode x
planTxMode (MayUseDb x) = ipTxmode x

planIsoLvl :: AppConfig -> ByteString -> DbActionPlan -> SQL.IsolationLevel
planIsoLvl AppConfig{configRoleIsoLvl} role actPlan = case actPlan of
  DbCrud _ CallReadPlan{crProc} -> fromMaybe roleIsoLvl $ pdIsoLvl crProc
  _ -> roleIsoLvl
  where
    roleIsoLvl = HM.findWithDefault SQL.ReadCommitted role configRoleIsoLvl

-- | Every statement the request needs, as one Applicative chain: the transaction
-- variables, the optional pre-request, then the plan's own queries. It yields the
-- request's outcome together with how the transaction must end, both derived from
-- the result set without a further round trip.
dbBody
  :: (StatementRunner t)
  => MainQuery
  -> DbActionPlan
  -> AppConfig
  -> Preferences
  -> [ResultStep]
  -> Bool
  -> t (Either Error DbResult, TxEnd)
dbBody MainQuery{..} actPlan AppConfig{..} Preferences{..} steps wantRollback =
  runStatement (dynStmt mqTxVars HD.noResult)
    *> traverse_ (\q -> runStatement $ dynStmt q HD.noResult) mqPreReq
    *> planBody
  where
    dynStmt snippet decoder =
      SQL.dynamicallyParameterized snippet decoder configDbPreparedStatements

    outcome resultSet res = case applySteps wantRollback steps resultSet of
      (Just err, end) -> (Left err, end)
      (Nothing, end) -> (Right res, end)

    planBody = case actPlan of
      -- EXPLAIN yields the plan text rather than a result set, and has no check to
      -- run against one.
      DbCrud True plan ->
        outcome (emptyResultSet Nothing)
          . DbPlanResult (pMedia plan)
          <$> runStatement (dynStmt mqMain planRow)
      DbCrud _ plan@WrappedReadPlan{} ->
        (\resultSet explainTotal -> outcome resultSet . DbCrudResult plan $ counted explainTotal resultSet)
          <$> runStatement (dynStmt mqMain (HD.singleRow $ standardRow True))
          <*> (join <$> traverse (\snippet -> runStatement $ dynStmt snippet decodeExplain) mqExplain)
      DbCrud _ plan@MutateReadPlan{} ->
        (\resultSet -> outcome resultSet $ DbCrudResult plan resultSet)
          <$> runStatement (dynStmt mqMain $ rowOr (emptyResultSet Nothing) False)
      DbCrud _ plan@CallReadPlan{} ->
        (\resultSet -> outcome resultSet $ DbCrudResult plan resultSet)
          <$> runStatement (dynStmt mqMain $ rowOr (emptyResultSet (Just 0)) True)
      MayUseDb plan -> openApiBody plan

    rowOr dflt noLocation = fromMaybe dflt <$> HD.rowMaybe (standardRow noLocation)

    counted explainTotal resultSet@RSStandard{rsTableTotal = tableTotal} =
      resultSet
        { rsTableTotal = case preferCount of
            Just PlannedCount -> explainTotal
            Just EstimatedCount ->
              if tableTotal > (fromIntegral <$> configDbMaxRows) then
                max <$> tableTotal <*> explainTotal
              else
                tableTotal
            _ -> tableTotal
        }

    decodeExplain :: HD.Result (Maybe Int64)
    decodeExplain =
      let row = HD.singleRow $ HH.column HD.bytea
      in  (^? L.nth 0 . L.key "Plan" . L.key "Plan Rows" . L._Integral) <$> row

    -- The three privilege queries are independent of each other, so they batch
    -- together into the same round trip as the rest of the request.
    openApiBody plan@InspectPlan{ipTables, ipRoutines} = case configOpenApiMode of
      OAFollowPriv ->
        ( \tableAccess accFuncs schDesc ->
            let tbls = HM.filterWithKey (\qi _ -> S.member qi tableAccess) ipTables
            in  inspected plan $ Just (tbls, accFuncs, schDesc)
        )
          <$> runStatement (dynStmt tblsQ decodeAccessibleIdentifiers)
          <*> runStatement (dynStmt funcsQ SchemaCache.decodeFuncs)
          <*> runStatement (dynStmt schQ decodeSchemaDesc)
      OAIgnorePriv ->
        (\schDesc -> inspected plan $ Just (ipTables, ipRoutines, schDesc))
          <$> runStatement (dynStmt schQ decodeSchemaDesc)
      OADisabled ->
        pure $ inspected plan Nothing
      where
        (tblsQ, funcsQ, schQ) = mqOpenAPI
        inspected p = outcome (emptyResultSet Nothing) . MaybeDbResult p

decodeSchemaDesc :: HD.Result (Maybe Text)
decodeSchemaDesc = join <$> HD.rowMaybe (HH.nullableColumn HD.text)

decodeAccessibleIdentifiers :: HD.Result (S.Set QualifiedIdentifier)
decodeAccessibleIdentifiers =
  let row =
        QualifiedIdentifier
          <$> HH.column HD.text
          <*> HH.column HD.text
  in  S.fromList <$> HD.rowList row

-- | We use rowList because when doing EXPLAIN (FORMAT TEXT), the result comes as many rows. FORMAT JSON comes as one.
planRow :: HD.Result BS.ByteString
planRow = BS.unlines <$> HD.rowList (HH.column HD.bytea)

standardRow :: Bool -> HD.Row ResultSet
standardRow noLocation =
  RSStandard <$> HH.nullableColumn HD.int8
    <*> HH.column HD.int8
    <*> (if noLocation then pure mempty else fmap splitKeyValue <$> HH.arrayColumn HD.bytea)
    <*> (fromMaybe mempty <$> HH.nullableColumn HD.bytea)
    <*> HH.nullableColumn HD.bytea
    <*> HH.nullableColumn HD.text
    <*> HH.nullableColumn HD.int8
  where
    splitKeyValue :: ByteString -> (ByteString, ByteString)
    splitKeyValue kv =
      let (k, v) = BS.break (== '=') kv
      in  (k, BS.tail v)
