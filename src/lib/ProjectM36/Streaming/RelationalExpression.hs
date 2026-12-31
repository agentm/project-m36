{-# LANGUAGE FlexibleContexts, ScopedTypeVariables, BangPatterns, FlexibleInstances, DeriveGeneric #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
module ProjectM36.Streaming.RelationalExpression where
import ProjectM36.Base
import ProjectM36.Streaming.RelationalExpression.Types
import ProjectM36.AttributeNamesBase
import ProjectM36.Error
import ProjectM36.RelationalExpression
import ProjectM36.RelationalExpression.Types
import ProjectM36.Attribute as A
import ProjectM36.Tuple
import ProjectM36.TransactionGraph
import ProjectM36.PinnedRelationalExpr
import ProjectM36.Cache.RelationalExprCache as RECache
import ProjectM36.DatabaseContext.Types
import ProjectM36.Relation (ContextTuples, attributes, contextTupleAtomForAttributeName, tupleSet)
import ProjectM36.WithNameExpr
import qualified ProjectM36.Relation.Representation.BTree as BT
import ProjectM36.Relation.Representation

import Streamly.Data.Stream (Stream)
import qualified Streamly.Data.Stream as Stream
import qualified Streamly.Data.Stream.Prelude as Stream
import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Data.Scanl as Scanl
import qualified Streamly.Internal.Data.Stream as SD
import qualified Streamly.Data.StreamK as StreamK
import Prettyprinter
import Prettyprinter.Render.Text

import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Control.Monad.IO.Class
import qualified Data.Vector as V
import qualified Data.HashSet as HS
import qualified Data.Set as S
import Control.DeepSeq (force)
import qualified Data.Text as T
import Control.Exception
import Control.Concurrent.STM
import qualified Data.UUID as U


-- | Get the original relational expression linked to the node. It can be used to generate the cache key, if relevant.
originalRelExpr :: RelExprExecPlanBase a t -> Maybe (RelationalExprBase AttributeNames a)
--originalRelExpr StreamTuplesFromCacheFilePlan{} = Nothing
--originalRelExpr ReadTuplesFromMemoryPlan{} = Nothing
originalRelExpr (RestrictTupleStreamPlan _ _ _ _ e) = Just e
originalRelExpr (ProjectTupleStreamPlan _ _ _ e) = Just e
originalRelExpr (RenameTupleStreamPlan _ _ _ e) = Just e
originalRelExpr (GroupTupleStreamPlan _ _ _ _ e) = Just e
originalRelExpr (UngroupTupleStreamPlan _ _ _ e) = Just e
originalRelExpr (ExtendTupleStreamPlan _ _ _ _ e) = Just e
originalRelExpr (RelationValuedAttributeStreamPlan _ _ e) = Just e
originalRelExpr (UnionTupleStreamsPlan _ _ _ e) = Just e
originalRelExpr (NaiveJoinTupleStreamsPlan _ _ _ e) = Just e
originalRelExpr (DifferenceTupleStreamsPlan _ _ _ e) = Just e
originalRelExpr (EqualTupleStreamsPlan _ _ _ e) = Just e
originalRelExpr (NotEqualTupleStreamsPlan _ _ _ e) = Just e
originalRelExpr MakeStaticRelationPlan{} = Nothing
originalRelExpr (MakeRelationFromExprsPlan mAttrExprs tupleExprs _) = Just (MakeRelationFromExprs mAttrExprs tupleExprs)
originalRelExpr (ExistingRelationPlan rel _) = Just (ExistingRelation rel)
originalRelExpr UniqueifyTupleStreamPlan{} = Nothing

{-
junction :: T.Text
junction = "\x251c\x2500"

horizontalLine :: T.Text
horizontalLine = "\x2502"
-}

-- | Create a plan Doc to show the user.
instance (Pretty t, Pretty a, Show a) => Pretty (RelExprExecPlanBase a t) where
  pretty expr =
    case expr of
{-      StreamTuplesFromCacheFilePlan attrs path t ->
        prettyNode "StreamTuplesFromCacheFilePlan" [pretty attrs, pretty path] [] t
      ReadTuplesFromMemoryPlan attrs _tupSet t ->
        prettyNode "ReadTuplesFromMemoryPlan" [pretty attrs, "<tuples elided"] [] t-}
      RestrictTupleStreamPlan _ predExpr expr' t _origExpr ->
        prettyNode "RestrictTupleStreamPlan" [pretty predExpr] [pretty expr'] t
      ProjectTupleStreamPlan attrs expr' t _ ->
        prettyNode "ProjectTupleStreamPlan " [pretty attrs] [pretty expr'] t
      RenameTupleStreamPlan attrs expr' t _ ->
        prettyNode "RenameTupleStreamPlan" [pretty attrs] [pretty expr'] t
      GroupTupleStreamPlan attrs nam expr' t _ ->
        prettyNode "GroupTupleStreamPlan" [pretty attrs <+> "as" <+> pretty nam] [pretty expr'] t
      UngroupTupleStreamPlan nam expr' t _ ->
        prettyNode "UngroupTupleStreamPlan" [pretty nam] [pretty expr'] t
      ExtendTupleStreamPlan _ extender expr' t _ ->
        prettyNode "ExtendTupleStreamPlan" [pretty extender] [pretty expr'] t
      RelationValuedAttributeStreamPlan relAttr t _ ->
        prettyNode "RelationValuedAttributeStreamPlan" [pretty relAttr] [] t
      UnionTupleStreamsPlan e1 e2 t _ ->
        prettyNode "UnionTupleStreamsPlan" [] [pretty e1, pretty e2] t
      NaiveJoinTupleStreamsPlan e1 e2 t _ ->
        prettyNode "NaiveJoinTupleStreamsPlan" [] [pretty e1, pretty e2] t
      DifferenceTupleStreamsPlan e1 e2 t _ ->
        prettyNode "DifferenceTupleStreamsPlan" [] [pretty e1, pretty e2] t
      EqualTupleStreamsPlan e1 e2 t _->
        prettyNode "EqualTupleStreamsPlan" [] [pretty e1, pretty e2] t
      NotEqualTupleStreamsPlan e1 e2 t _ ->
        prettyNode "NotEqualTupleStreamsPlan" [] [pretty e1, pretty e2] t
      MakeStaticRelationPlan attrs _tupSet t ->
        prettyNode "MakeStaticRelationPlan" [pretty attrs] ["<tuples elided>"] t
      MakeRelationFromExprsPlan mAttrs tupExprs t ->
        prettyNode "MakeRelationFromExprsPlan" [pretty mAttrs] [pretty tupExprs] t
      ExistingRelationPlan rel t ->
        prettyRelation "ExistingRelationPlan" rel t
      UniqueifyTupleStreamPlan e t ->
        prettyNode "UniqueifyTupleStreamPlan" [] [pretty e] t
{-      AlternativePlan one remainder t ->
        prettyNode "AlternativePlan" [] (pretty one : (map pretty (NE.toList remainder))) t-}
{-      RacePlan one remainder t ->
        prettyNode "RacePlan" [] (pretty one : (map pretty (NE.toList remainder))) t -}
    where
      prettyNode :: forall b. T.Text -> [Doc b] -> [Doc b] -> t -> Doc b
      prettyNode nodeName details subexprs execInfo =
        vsep ([pretty nodeName] <>
          map (indent 2) details <>
          [indent 3 (pretty execInfo)] <>
          map (indent 4) subexprs)
      prettyRelation :: forall b. T.Text -> Relation -> t -> Doc b
      prettyRelation nodeName rel execInfo =
        vsep (pretty nodeName :
         [indent 2 (pretty (attributes rel)),
          indent 4 (pretty (tupleSet rel)),
          indent 3 (pretty execInfo)]
             )



parensList :: [Doc ann] -> Doc ann
parensList = group . encloseSep (flatAlt "( " "(") (flatAlt " )" ")") ", "
      
--todo- identify nodes which need uniqueifying
planGraphRefRelationalExpr :: GraphRefRelationalExpr -> 
                              GraphRefRelationalExprEnv -> 
                              Either RelationalError GraphRefRelExprExecPlan
planGraphRefRelationalExpr (RelationVariable name tid) gfEnv = do
  ctx <- runGraphRefRelationalExprM gfEnv (gfDatabaseContextForMarker tid)
  let graph = gre_graph gfEnv
  rvMap <- resolveDBC' graph ctx relationVariables
  case M.lookup name rvMap of
    Nothing -> Left (RelVarNotDefinedError name)
    Just rvExpr -> planGraphRefRelationalExpr rvExpr gfEnv
planGraphRefRelationalExpr orig@(RelationValuedAttribute relAttrName) gfEnv = do
  case A.attributeForName relAttrName (envAttributes gfEnv) of
    Left err -> throw err
    Right relAttr -> 
      pure (RelationValuedAttributeStreamPlan relAttr () orig)
  
planGraphRefRelationalExpr orig@(Project attrNames expr) gfEnv = do
  -- if the expression is a Ord-based restriction on attribute A and the projection is on attribute A, we can suggest a simple btree for filtering
  exprT <- runGraphRefRelationalExprM gfEnv (typeForGraphRefRelationalExpr expr)
  --if we know that the projection attributes represent a key, then we don't need to run the uniquification
  case projectionAttributesForNames attrNames (attributes exprT) of
    Left err -> Left err
    Right attrs' -> do
      subExpr <- planGraphRefRelationalExpr expr gfEnv
      pure (UniqueifyTupleStreamPlan (ProjectTupleStreamPlan attrs' subExpr () orig) ())
  
planGraphRefRelationalExpr orig@(Union exprA exprB) state = do  
  planA <- planGraphRefRelationalExpr exprA state
  planB <- planGraphRefRelationalExpr exprB state
  pure (UnionTupleStreamsPlan planA planB () orig)
  
planGraphRefRelationalExpr orig@(Join exprA exprB) state = do  
  planA <- planGraphRefRelationalExpr exprA state
  planB <- planGraphRefRelationalExpr exprB state
  pure (NaiveJoinTupleStreamsPlan planA planB () orig)
  
planGraphRefRelationalExpr orig@(Difference exprA exprB) state = do
  planA <- planGraphRefRelationalExpr exprA state
  planB <- planGraphRefRelationalExpr exprB state
  pure (DifferenceTupleStreamsPlan planA planB () orig)

planGraphRefRelationalExpr (MakeStaticRelation attributeSet tupSet) _ = pure (MakeStaticRelationPlan attributeSet tupSet ())

-- MakeRelationFromExprs could include expensive atom functions
planGraphRefRelationalExpr (MakeRelationFromExprs mAttrExprs tupExprs) _gfEnv =
  pure (MakeRelationFromExprsPlan mAttrExprs tupExprs ())
  
planGraphRefRelationalExpr (ExistingRelation rel) _ = pure (ExistingRelationPlan rel ())  

planGraphRefRelationalExpr orig@(Rename renameAssoc relExpr) state = 
  RenameTupleStreamPlan renameAssoc <$> planGraphRefRelationalExpr relExpr state <*> pure () <*> pure orig
  
planGraphRefRelationalExpr orig@(Group groupAttrNames newAttrName relExpr) gfEnv = do
  groupAttrs <- runGraphRefRelationalExprM gfEnv $ do
    groupTypes <- typeForGraphRefRelationalExpr (Project groupAttrNames relExpr)
    pure (attributes groupTypes)
  GroupTupleStreamPlan groupAttrs newAttrName <$> planGraphRefRelationalExpr relExpr gfEnv <*> pure () <*> pure orig
  
planGraphRefRelationalExpr orig@(Ungroup attrName relExpr) state = 
  UngroupTupleStreamPlan attrName <$> planGraphRefRelationalExpr relExpr state <*> pure () <*> pure orig
  
planGraphRefRelationalExpr origExpr@(Restrict predExpr relExpr) gfEnv = do
  rfilt <- runGraphRefRelationalExprM gfEnv $ do
    exprT <- typeForGraphRefRelationalExpr relExpr    
    predicateRestrictionFilter (attributes exprT) predExpr
  RestrictTupleStreamPlan rfilt predExpr <$> planGraphRefRelationalExpr relExpr gfEnv <*> pure () <*> pure origExpr
  
planGraphRefRelationalExpr orig@(Equals relExprA relExprB) state =   
  EqualTupleStreamsPlan <$> planGraphRefRelationalExpr relExprA state <*> planGraphRefRelationalExpr relExprB state <*> pure () <*> pure orig
  
planGraphRefRelationalExpr orig@(NotEquals relExprA relExprB) state =
  NotEqualTupleStreamsPlan <$> planGraphRefRelationalExpr relExprA state <*> planGraphRefRelationalExpr relExprB state <*> pure () <*> pure orig
  
planGraphRefRelationalExpr orig@(Extend extendTupleExpr relExpr) gfEnv = do
  subExprT <- runGraphRefRelationalExprM gfEnv (typeForGraphRefRelationalExpr relExpr)
  extendProc <- runGraphRefRelationalExprM gfEnv (extendGraphRefTupleExpressionProcessor (attributes subExprT) extendTupleExpr)
  ExtendTupleStreamPlan extendProc extendTupleExpr <$> planGraphRefRelationalExpr relExpr gfEnv <*> pure () <*> pure orig

planGraphRefRelationalExpr (With macros expr) gfEnv = 
  --TODO: determine if macros should be expanded or executed separately- perhaps calculate how many times a macro appears and it's calculation and size cost to determine if it should be precalculated.
  planGraphRefRelationalExpr (substituteWithNameMacros macros expr) gfEnv

data StreamEvent =
  TupleEvent !RelationTuple |
  PlanSummaryEvent !PostExecutionGraphRefRelExprExecPlan

data StreamRelation m = StreamRelation {
  sRelAttributes :: Attributes,
  sRelEventStream :: Stream m StreamEvent
  }

-- | Extract only the tuple stream from a 'StreamRelation', discarding plan summary events.
sRelTupStream :: Monad m => StreamRelation m -> Stream m RelationTuple
sRelTupStream = Stream.mapMaybe extractTuple . sRelEventStream
  where
    extractTuple (TupleEvent t) = Just t
    extractTuple (PlanSummaryEvent _) = Nothing

foldEventStream ::
  Monad m =>
  Stream m StreamEvent ->
  m ([RelationTuple], Maybe PostExecutionGraphRefRelExprExecPlan)
foldEventStream eventS = do
  (revTups, mPlan) <- Stream.fold (Fold.foldl' step ([], Nothing)) eventS
  pure (reverse revTups, mPlan)
  where
    step (acc, mPlan) (TupleEvent t) = (t : acc, mPlan)
    step (acc, _) (PlanSummaryEvent p) = (acc, Just p)

foldEventStreamToHashSet ::
  Monad m =>
  Stream m StreamEvent ->
  m (HS.HashSet RelationTuple, Maybe PostExecutionGraphRefRelExprExecPlan)
foldEventStreamToHashSet =
  Stream.fold (Fold.foldl' step (mempty, Nothing))
  where
    step (!acc, mPlan) (TupleEvent t) = (HS.insert t acc, mPlan)
    step (!acc, _) (PlanSummaryEvent p) = (acc, Just p)

-- | Process a tuple stream into a Relation along with its post-execution plan summary. This function presumes all validation has already been completed and will not remove duplicate tuples or tuples which do not match the attributes.
streamRelationAsRelationWithPlan ::
  Monad m =>
  StreamRelation m ->
  m (Relation, Maybe PostExecutionGraphRefRelExprExecPlan)
streamRelationAsRelationWithPlan (StreamRelation attrs eventS) = do
  (tupSet, mPlan) <- foldEventStream eventS
  pure (Relation attrs (RelationTupleSet tupSet), mPlan)

-- | Process a tuple stream into a Relation. This function presumes all validation has already been completed and will not remove duplicate tuples or tuples which do not match the attributes.
streamRelationAsRelation :: Monad m => StreamRelation m -> m Relation
streamRelationAsRelation relS = fst <$> streamRelationAsRelationWithPlan relS

-- | Convert a raw tuple stream into a 'StreamEvent' stream, counting emitted tuples via 'Stream.scanl' and appending the finalized plan summary event at the end.
tupleStreamWithPlan ::
  Monad m =>
  (Int -> PostExecutionGraphRefRelExprExecPlan) ->
  Stream m RelationTuple ->
  Stream m StreamEvent
tupleStreamWithPlan mkPlan tupS =
  Stream.mapMaybe id $
    Stream.scanl (fmap snd (Scanl.mkScanl step (0 :: Int, Nothing))) $
      Stream.append (fmap Just tupS) (Stream.fromList [Nothing])
  where
    step (!cnt, _) (Just tup) =
      let !cnt' = cnt + 1
      in (cnt', Just (TupleEvent tup))
    step (!cnt, _) Nothing =
      (cnt, Just (PlanSummaryEvent (mkPlan cnt)))

-- a local variant of parallel stream map which includes deepseq and execution plan tracking
streamRelationMap ::
  MonadIO m =>
  Attributes ->
  (RelationTuple -> m RelationTuple) ->
  (PostExecutionGraphRefRelExprExecPlan -> PlanNodeExecutionInfo -> PostExecutionGraphRefRelExprExecPlan) ->
  StreamRelation m ->
  StreamRelation m
streamRelationMap newAttrs fun wrapPlan (StreamRelation _ eventSIn) =
  StreamRelation newAttrs $
    Stream.mapMaybe id $
      Stream.scanl (fmap snd (Scanl.mkScanlM step (pure (0 :: Int, Nothing)))) eventSIn
  where
    step (!cnt, _) (TupleEvent tup) = do
      tup' <- fun tup
      tup'' <- liftIO $ evaluate (force tup')
      let !cnt' = cnt + 1
      pure (cnt', Just (TupleEvent tup''))
    step (!cnt, _) (PlanSummaryEvent childPlan) =
      pure (cnt, Just (PlanSummaryEvent (wrapPlan childPlan (ProcessedTupleCountExecutionInfo cnt))))

-- | Filter tuples in an event stream while counting only those that pass the filter, preserving the child's plan summary even if all tuples are filtered out.
filterEventStreamM ::
  Monad m =>
  (RelationTuple -> m Bool) ->
  (PostExecutionGraphRefRelExprExecPlan -> PlanNodeExecutionInfo -> PostExecutionGraphRefRelExprExecPlan) ->
  Stream m StreamEvent ->
  Stream m StreamEvent
filterEventStreamM predM wrapPlan eventSIn =
  Stream.mapMaybe id $
    Stream.scanl (fmap snd (Scanl.mkScanlM step (pure (0 :: Int, Nothing)))) eventSIn
  where
    step (!cnt, _) (TupleEvent tup) = do
      keep <- predM tup
      if keep
        then do
          let !cnt' = cnt + 1
          pure (cnt', Just (TupleEvent tup))
        else pure (cnt, Nothing)
    step (!cnt, _) (PlanSummaryEvent childPlan) =
      pure (cnt, Just (PlanSummaryEvent (wrapPlan childPlan (ProcessedTupleCountExecutionInfo cnt))))

-- | Expand each tuple into zero or more tuples while counting total emitted tuples and propagating the plan summary.
concatMapEventStream ::
  Monad m =>
  (RelationTuple -> [RelationTuple]) ->
  (PostExecutionGraphRefRelExprExecPlan -> PlanNodeExecutionInfo -> PostExecutionGraphRefRelExprExecPlan) ->
  Stream m StreamEvent ->
  Stream m StreamEvent
concatMapEventStream expandTuple wrapPlan eventSIn =
  Stream.concatMap Stream.fromList $
    Stream.scanl (fmap snd (Scanl.mkScanl step (0 :: Int, []))) eventSIn
  where
    step (!cnt, _) (TupleEvent tup) =
      let expanded = expandTuple tup
          !cnt' = cnt + length expanded
      in (cnt', map TupleEvent expanded)
    step (!cnt, _) (PlanSummaryEvent childPlan) =
      (cnt, [PlanSummaryEvent (wrapPlan childPlan (ProcessedTupleCountExecutionInfo cnt))])

addExecInfo :: GraphRefRelExprExecPlan -> PlanNodeExecutionInfo -> PostExecutionGraphRefRelExprExecPlan
addExecInfo plan info =
  fmap (const info) plan

setRootExecInfo ::
  RelExprExecPlanBase marker execInfo ->
  execInfo ->
  RelExprExecPlanBase marker execInfo
setRootExecInfo plan info =
  case plan of
    RestrictTupleStreamPlan rfilt predExpr e _ orig -> RestrictTupleStreamPlan rfilt predExpr e info orig
    ProjectTupleStreamPlan attrs e _ orig -> ProjectTupleStreamPlan attrs e info orig
    RenameTupleStreamPlan attrsAssoc e _ orig -> RenameTupleStreamPlan attrsAssoc e info orig
    GroupTupleStreamPlan groupAttrs attrName e _ orig -> GroupTupleStreamPlan groupAttrs attrName e info orig
    UngroupTupleStreamPlan attrName e _ orig -> UngroupTupleStreamPlan attrName e info orig
    ExtendTupleStreamPlan proc extExpr e _ orig -> ExtendTupleStreamPlan proc extExpr e info orig
    RelationValuedAttributeStreamPlan attr _ orig -> RelationValuedAttributeStreamPlan attr info orig
    UnionTupleStreamsPlan e1 e2 _ orig -> UnionTupleStreamsPlan e1 e2 info orig
    NaiveJoinTupleStreamsPlan e1 e2 _ orig -> NaiveJoinTupleStreamsPlan e1 e2 info orig
    DifferenceTupleStreamsPlan e1 e2 _ orig -> DifferenceTupleStreamsPlan e1 e2 info orig
    EqualTupleStreamsPlan e1 e2 _ orig -> EqualTupleStreamsPlan e1 e2 info orig
    NotEqualTupleStreamsPlan e1 e2 _ orig -> NotEqualTupleStreamsPlan e1 e2 info orig
    MakeStaticRelationPlan attrs tupSet _ -> MakeStaticRelationPlan attrs tupSet info
    MakeRelationFromExprsPlan mAttrExprs tupExprs _ -> MakeRelationFromExprsPlan mAttrExprs tupExprs info
    ExistingRelationPlan rel _ -> ExistingRelationPlan rel info
    UniqueifyTupleStreamPlan e _ -> UniqueifyTupleStreamPlan e info

markCachedPlan :: GraphRefRelExprExecPlan -> Int -> PostExecutionGraphRefRelExprExecPlan
markCachedPlan plan tupCount =
  setRootExecInfo (addExecInfo plan NotExecutedExecutionInfo) (ServedFromMemoryCacheExecutionInfo tupCount)
  

type CacheKeyBlackList = HS.HashSet PinnedRelationalExpr
--until we can stream results to disk or socket, we return a lazy-list-based Relation
-- | Build a tuple stream from an execution plan to enable parallel execution.
executePlan :: GraphRefRelExprExecPlan -> ContextTuples -> GraphRefRelationalExprEnv -> CacheKeyBlackList -> RelExprCache -> IO (Either RelationalError (StreamRelation IO))
{-executePlan (ReadTuplesFromMemoryPlan attrs tupSet ()) _ _ _cache =
  pure $ StreamRelation attrs (Stream.fromList (asList tupSet))
executePlan (StreamTuplesFromCacheFilePlan{}) _ _ _cache =
  --todo: enable streaming tuples from file
  undefined
-}
executePlan plan ctxTuples gfEnv cacheKeyBlackList cache = do  
  -- check if plan is available in cache
  let checkCacheOr noCacheExec =
        case originalRelExpr plan of
          Nothing -> noCacheExec
          Just origRelExpr ->
            case toPinnedRelationalExpr origRelExpr of
              Nothing ->  -- no cache key available for plan
                noCacheExec
              Just cacheKey -> do
                mCachedVal <-
                  if cacheKey `HS.member` cacheKeyBlackList then -- the blacklist prevents infinite recursion into the cache
                    pure Nothing
                  else do
                    -- in the future, we may want to examine something other than the fastest entry, for example, to reduce IO or CPU usage
                    liftIO $ atomically $ RECache.lookupFastestEntry cacheKey cache
                case mCachedVal of -- check if the key is in the cache
                  Nothing -> noCacheExec
                  Just cacheInfo ->
                    case result cacheInfo of
                      -- a btree is probably not that valuable here, but we may have this format for a different query and use it as a proxy for sorted data
                      BTreeRep _pinnedRelExpr attrs btree -> do
                        pure (Right (StreamRelation attrs (tupleStreamWithPlan (markCachedPlan plan) (BT.toTupleStream attrs btree))))
                      PinnedExpressionRep pinnedRelExpr -> do
                        -- plan and execute alternative, cached expression which is equivalent to the results of the origPlan
                        let eNewPlan = planGraphRefRelationalExpr (toGraphRefRelationalExpr pinnedRelExpr) (freshGraphRefRelationalExprEnv Nothing emptyTransactionGraph)
                        case eNewPlan of
                          Left err -> pure (Left err)
                          Right newPlan -> do
                            executePlan newPlan ctxTuples gfEnv (HS.insert cacheKey cacheKeyBlackList) cache --prevent infinite loop using key blacklist
                      UnsortedTupleSetRep attrs tupSet -> do
                        pure (Right (StreamRelation attrs (tupleStreamWithPlan (markCachedPlan plan) (Stream.fromList (asList tupSet)))))
                      SortedTuplesRep _tupList _sortInfo -> error "sortedtupsrep unimplemented"
--                      BTreeRep _pexpr bt -> error "unimplemented"
  case plan of
    RenameTupleStreamPlan attrsAssoc expr () orig -> do
      checkCacheOr $ do
        eRelS <- executePlan expr ctxTuples gfEnv cacheKeyBlackList cache
        case eRelS of
          Left err -> pure (Left err)
          Right relS -> do
            let newAttrs = renameAttributes' attrsAssoc (sRelAttributes relS)
                wrapPlan childPlan execInfo = RenameTupleStreamPlan attrsAssoc childPlan execInfo orig
            --potential optimization- lookup attrs in advance to rename the correct vector index
            pure (Right (streamRelationMap newAttrs (pure . tupleRenameAttributes attrsAssoc) wrapPlan relS))
            
    RestrictTupleStreamPlan restrictionFilter predExpr expr () origExpr ->
      checkCacheOr $ do
        eStream <- executePlan expr ctxTuples gfEnv cacheKeyBlackList cache
        case eStream of
          Left err -> pure (Left err)
          Right (StreamRelation attrs eventS) -> do
      -- since we are building up a stream data structure, we can represent in-stream failure using exceptions- we won't be able to execute the stream here to extract errors
            let filt t =
                  pure $ case restrictionFilter t ctxTuples of
                           Left err -> throw err -- this will blow up in a separate thread but streamly should shuttle it to the caller (I hope)
                           Right !t' -> t'
                wrapPlan childPlan execInfo =
                  RestrictTupleStreamPlan restrictionFilter predExpr childPlan execInfo origExpr
                eventS' = filterEventStreamM filt wrapPlan eventS
            pure (Right (StreamRelation attrs eventS'))
    ProjectTupleStreamPlan attrs expr () orig -> do
      -- if the attrs are empty, then we can use a btree to check for existence on the expr
      checkCacheOr $ do
        eS <- executePlan expr ctxTuples gfEnv cacheKeyBlackList cache
        case eS of
          Left err -> pure (Left err)
          Right relS -> do
            --optimize by projecting on vector indexes instead
            let projector t =
                  pure $ case tupleProject attrs t of
                           Left err -> throw err
                           Right t' -> t'
                wrapPlan childPlan execInfo = ProjectTupleStreamPlan attrs childPlan execInfo orig
            pure (Right (streamRelationMap attrs projector wrapPlan relS))
    UnionTupleStreamsPlan exprA exprB () orig -> do
      checkCacheOr $ do
        --ideally, the streams would have pre-ordered tuples and we could zip them together right away- if we have an ordered representation, we can drop the sorting here
  -- glue two streams together, then uniqueify
        ePlanA <- executePlan exprA ctxTuples gfEnv cacheKeyBlackList cache
        ePlanB <- executePlan exprB ctxTuples gfEnv cacheKeyBlackList cache
        case ePlanA of
          Left err -> pure (Left err)
          Right (StreamRelation attrsA eventSa) ->
            case ePlanB of
              Left err -> pure (Left err)
              Right (StreamRelation _ eventSb) -> do
                let merged = Stream.parList id [fmap Left eventSa, fmap Right eventSb]
                    step (!cnt, mPlanA, mPlanB, _) ev =
                      case ev of
                        Left (TupleEvent t) ->
                          let !cnt' = cnt + 1
                          in (cnt', mPlanA, mPlanB, Just (TupleEvent t))
                        Right (TupleEvent t) ->
                          let !cnt' = cnt + 1
                          in (cnt', mPlanA, mPlanB, Just (TupleEvent t))
                        Left (PlanSummaryEvent pA) ->
                          case mPlanB of
                            Just pB ->
                              (cnt, Just pA, mPlanB, Just (PlanSummaryEvent (UnionTupleStreamsPlan pA pB (ProcessedTupleCountExecutionInfo cnt) orig)))
                            Nothing ->
                              (cnt, Just pA, Nothing, Nothing)
                        Right (PlanSummaryEvent pB) ->
                          case mPlanA of
                            Just pA ->
                              (cnt, mPlanA, Just pB, Just (PlanSummaryEvent (UnionTupleStreamsPlan pA pB (ProcessedTupleCountExecutionInfo cnt) orig)))
                            Nothing ->
                              (cnt, Nothing, Just pB, Nothing)
                    getOut (_, _, _, out) = out
                    eventS' = Stream.mapMaybe id $
                      Stream.scanl (fmap getOut (Scanl.mkScanl step (0 :: Int, Nothing, Nothing, Nothing))) merged
                pure (Right (StreamRelation attrsA eventS'))
    EqualTupleStreamsPlan exprA exprB () orig -> do
      checkCacheOr $ do
        ePlanA <- executePlan exprA ctxTuples gfEnv cacheKeyBlackList cache
        ePlanB <- executePlan exprB ctxTuples gfEnv cacheKeyBlackList cache
        case ePlanA of
          Left err -> pure (Left err)
          Right (StreamRelation _ eventSa) ->
            case ePlanB of
              Left err -> pure (Left err)
              Right (StreamRelation _ eventSb) -> do
                let eventS' = SD.unCross $ do
                      (tA, mPlanA) <- liftIO $ foldEventStreamToHashSet eventSa
                      (tB, mPlanB) <- liftIO $ foldEventStreamToHashSet eventSb
                      let planA = fromMaybe (addExecInfo exprA NotExecutedExecutionInfo) mPlanA
                          planB = fromMaybe (addExecInfo exprB NotExecutedExecutionInfo) mPlanB
                          resTups = [RelationTuple mempty mempty | tA == tB]
                          mkPlan cnt = EqualTupleStreamsPlan planA planB (ProcessedTupleCountExecutionInfo cnt) orig
                      SD.Nested $ tupleStreamWithPlan mkPlan (Stream.fromList resTups)
                pure (Right (StreamRelation mempty eventS'))
    RelationValuedAttributeStreamPlan relAttr () orig -> checkCacheOr $ do
      case contextTupleAtomForAttributeName ctxTuples (A.attributeName relAttr) of
        Left err -> pure (Left err)
        Right relAtom@(RelationAtom{}) -> do
          let newTup = RelationTuple (A.singleton relAttr) (V.singleton relAtom)
              mkPlan cnt = RelationValuedAttributeStreamPlan relAttr (ProcessedTupleCountExecutionInfo cnt) orig
              eventS = tupleStreamWithPlan mkPlan (Stream.fromList [newTup])
          pure (Right (StreamRelation (A.singleton relAttr) eventS))
        Right _ -> pure (Left (AttributeIsNotRelationValuedError (A.attributeName relAttr)))
    NotEqualTupleStreamsPlan exprA exprB () orig -> checkCacheOr $ do
      ePlanA <- executePlan exprA ctxTuples gfEnv cacheKeyBlackList cache
      ePlanB <- executePlan exprB ctxTuples gfEnv cacheKeyBlackList cache
      case ePlanA of
        Left err -> pure (Left err)
        Right (StreamRelation _ eventSa) ->
          case ePlanB of
            Left err -> pure (Left err)
            Right (StreamRelation _ eventSb) -> do
              let eventS' = SD.unCross $ do
                    (tA, mPlanA) <- liftIO $ foldEventStreamToHashSet eventSa
                    (tB, mPlanB) <- liftIO $ foldEventStreamToHashSet eventSb
                    let planA = fromMaybe (addExecInfo exprA NotExecutedExecutionInfo) mPlanA
                        planB = fromMaybe (addExecInfo exprB NotExecutedExecutionInfo) mPlanB
                        resTups = [RelationTuple mempty mempty | tA /= tB]
                        mkPlan cnt = NotEqualTupleStreamsPlan planA planB (ProcessedTupleCountExecutionInfo cnt) orig
                    SD.Nested $ tupleStreamWithPlan mkPlan (Stream.fromList resTups)
              pure (Right (StreamRelation mempty eventS'))
    MakeStaticRelationPlan attrs tupSet () -> checkCacheOr $ do
      let mkPlan cnt = MakeStaticRelationPlan attrs tupSet (ProcessedTupleCountExecutionInfo cnt)
      pure (Right (StreamRelation attrs (tupleStreamWithPlan mkPlan (Stream.fromList (asList tupSet)))))
    MakeRelationFromExprsPlan mAttrExprs tupExprs () -> checkCacheOr $ do
      let expr = MakeRelationFromExprs mAttrExprs tupExprs
      case runGraphRefRelationalExprM gfEnv (evalGraphRefRelationalExpr expr) of
        Left err -> pure (Left err)
        Right rel ->
          let mkPlan cnt = MakeRelationFromExprsPlan mAttrExprs tupExprs (ProcessedTupleCountExecutionInfo cnt)
          in pure (Right (StreamRelation (attributes rel) (tupleStreamWithPlan mkPlan (Stream.fromList (asList (tupleSet rel))))))
    ExistingRelationPlan rel () -> do
      let mkPlan cnt = ExistingRelationPlan rel (ProcessedTupleCountExecutionInfo cnt)
      pure (Right (StreamRelation (attributes rel) (tupleStreamWithPlan mkPlan (Stream.fromList (asList (tupleSet rel))))))
    ExtendTupleStreamPlan extendProc@(newAttrs, extendProcessor) extendExpr expr () orig -> checkCacheOr $ do
      eRelS <- executePlan expr ctxTuples gfEnv cacheKeyBlackList cache
      case eRelS of
        Left err -> pure (Left err)
        Right relS -> do
          let extender tup =
                case extendProcessor tup ctxTuples of
                  Left err -> throw err
                  Right t' -> pure t'
              wrapPlan childPlan execInfo = ExtendTupleStreamPlan extendProc extendExpr childPlan execInfo orig
          pure (Right (streamRelationMap newAttrs extender wrapPlan relS))
    NaiveJoinTupleStreamsPlan exprA exprB () orig -> checkCacheOr $ do
      --naive join by scanning both exprB into a list for repeated O(n^2) scans which is fine for "small" tables
      eSA <- executePlan exprA ctxTuples gfEnv cacheKeyBlackList cache
      eSB <- executePlan exprB ctxTuples gfEnv cacheKeyBlackList cache
      case eSA of
        Left err -> pure (Left err)
        Right (StreamRelation attrsA eventSa) ->
          case eSB of
            Left err -> pure (Left err)
            Right (StreamRelation attrsB eventSb) -> do
              case joinAttributes attrsA attrsB of
                Left err -> pure (Left err)
                Right attrsOut -> do
                  let eventS' = SD.unCross $ do
                        (bTupleList, mPlanB) <- liftIO $ foldEventStream eventSb
                        let planB = fromMaybe (addExecInfo exprB NotExecutedExecutionInfo) mPlanB
                            tupleJoiner :: RelationTuple -> [RelationTuple]
                            tupleJoiner tupleFromA =
                              concatMap (\tupleFromB ->
                                        case singleTupleJoin attrsOut tupleFromA tupleFromB of
                                          Left err -> throw err
                                          Right Nothing -> []
                                          Right (Just joinedTuple) -> [joinedTuple]
                                    ) bTupleList
                            wrapPlan planA execInfo = NaiveJoinTupleStreamsPlan planA planB execInfo orig
                        SD.Nested $ concatMapEventStream tupleJoiner wrapPlan eventSa
                  pure (Right (StreamRelation attrsOut eventS'))
                  
    DifferenceTupleStreamsPlan exprA exprB () orig -> checkCacheOr $ do
      eSA <- executePlan exprA ctxTuples gfEnv cacheKeyBlackList cache
      eSB <- executePlan exprB ctxTuples gfEnv cacheKeyBlackList cache
      case eSA of
        Left err -> pure (Left err)
        Right (StreamRelation attrsA eventSa) ->
          case eSB of
            Left err -> pure (Left err)
            Right (StreamRelation _ eventSb) -> do
              let eventS' = SD.unCross $ do
                    (bTupleList, mPlanB) <- liftIO $ foldEventStream eventSb
                    let planB = fromMaybe (addExecInfo exprB NotExecutedExecutionInfo) mPlanB
                        wrapPlan planA execInfo = DifferenceTupleStreamsPlan planA planB execInfo orig
                    SD.Nested $ filterEventStreamM (\t -> pure (t `notElem` bTupleList)) wrapPlan eventSa
              pure (Right (StreamRelation attrsA eventS'))
    GroupTupleStreamPlan groupAttrs newAttrName expr () orig -> checkCacheOr $ do
      --naive implementation scans for image relation for each grouped value
      eS <- executePlan expr ctxTuples gfEnv cacheKeyBlackList cache
      case eS of
        Left err -> pure (Left err)
        Right (StreamRelation attrsIn eventS) -> do
          let nonGroupAttrNames = nonMatchingAttributeNameSet groupAttrNames (A.attributeNameSet attrsIn)
              groupAttrNames = A.attributeNameSet groupAttrs
          case projectionAttributesForNames nonGroupAttrNames attrsIn of
            Left err -> pure (Left err)
            Right nonGroupProjectionAttributes -> do
              case projectionAttributesForNames groupAttrNames attrsIn of
                Left err -> pure (Left err)
                Right groupProjectionAttributes -> do
                  let outAttrs = addAttribute newAttr nonGroupProjectionAttributes
                      matchAttrs = V.fromList $ S.toList $ attributeNameSet nonGroupProjectionAttributes
                      newAttr = Attribute newAttrName (RelationAtomType groupProjectionAttributes)
                      ehandler (Left err) = throw err
                      ehandler (Right t) = t
                      eventS' = SD.unCross $ do
                        (origTupList, mChildPlan) <- liftIO $ foldEventStream eventS
                        let childPlan = fromMaybe (addExecInfo expr NotExecutedExecutionInfo) mChildPlan
                            nonGroupProjectionTups = HS.fromList (map (ehandler . tupleProject nonGroupProjectionAttributes) origTupList)
                            -- find matching tuples from list
                            singleTupleGroupMatcher tup =
                              let matchingTuples =
                                    filter (\groupTup ->
                                          atomsForAttributeNames matchAttrs tup == atomsForAttributeNames matchAttrs groupTup) origTupList
                                  newtups = RelationTupleSet $ map (ehandler . tupleProject groupProjectionAttributes) matchingTuples 
                                  groupedRel = Relation groupProjectionAttributes newtups
                              in
                                tupleExtend tup (RelationTuple (A.singleton newAttr) (V.singleton (RelationAtom groupedRel)))
                            groupedTupS = fmap singleTupleGroupMatcher (StreamK.toStream (StreamK.fromFoldable nonGroupProjectionTups))
                            mkPlan cnt = GroupTupleStreamPlan groupAttrs newAttrName childPlan (ProcessedTupleCountExecutionInfo cnt) orig
                        SD.Nested $ tupleStreamWithPlan mkPlan groupedTupS
                  pure (Right (StreamRelation outAttrs eventS'))
    UngroupTupleStreamPlan groupAttrName expr () orig -> checkCacheOr $ do
      eS <- executePlan expr ctxTuples gfEnv cacheKeyBlackList cache
      case eS of
        Left err -> pure (Left err)
        Right (StreamRelation attrsIn eventS) -> do
          case atomTypeForAttributeName groupAttrName attrsIn of
            Right (RelationAtomType subRelAttrs) -> do
              let outAttrs = attrsIn <> subRelAttrs
                  ungroup' tup =
                    --unwrap subrelation
                    let subrel = case atomForAttributeName groupAttrName tup of
                          Left err -> throw err
                          Right (RelationAtom r) -> r
                          Right _ -> throw (AttributeIsNotRelationValuedError groupAttrName) --typechecker should ensure that this never happens
                    in
                      map (tupleExtend tup) (asList (tupleSet subrel))
                  wrapPlan childPlan execInfo = UngroupTupleStreamPlan groupAttrName childPlan execInfo orig
              pure (Right (StreamRelation outAttrs (concatMapEventStream ungroup' wrapPlan eventS)))
            _ -> pure (Left (AttributeIsNotRelationValuedError groupAttrName))
    UniqueifyTupleStreamPlan e () -> checkCacheOr $ do
      eS <- executePlan e ctxTuples gfEnv cacheKeyBlackList cache
      case eS of
        Left err -> pure (Left err)
        Right (StreamRelation attrs eventS) -> do
          let eventS' = SD.unCross $ do
                (uniqTups, mChildPlan) <- liftIO $ foldEventStreamToHashSet eventS
                let childPlan = fromMaybe (addExecInfo e NotExecutedExecutionInfo) mChildPlan
                    mkPlan cnt = UniqueifyTupleStreamPlan childPlan (ProcessedTupleCountExecutionInfo cnt)
                SD.Nested $ tupleStreamWithPlan mkPlan (StreamK.toStream (StreamK.fromFoldable uniqTups))
          pure (Right (StreamRelation attrs eventS'))
{-    AlternativePlan first remainder () -> do
      -- catch cache miss exception- the cache entry may have been deleted
      let initOptions = first : NE.init remainder
          lastOption = NE.last remainder -- if the last option throws an exception, just bubble it up
      --convert to streamly
          runOptions :: (MonadIO m, MonadAsync m) => [GraphRefRelExprExecPlan] -> GraphRefRelExprExecPlan -> StreamRelation m
          runOptions (fstStream:remStream) finalStream =
            Stream.handle (\(_e :: CacheMissException) -> runOptions remStream finalStream) fstStream -- we may have other alternative-triggering exceptions in the future
          runOptions [] finalStream = finalStream
      initStreams <- mapM ((flip executePlan) ctx) initOptions
      finalStream <- executePlan lastOption ctx
      pure $ runOptions initStreams finalStream
  -}                         

relationTrue :: (MonadIO m, Stream.MonadAsync m) => StreamRelation m
relationTrue = StreamRelation mempty (Stream.fromList [TupleEvent (RelationTuple mempty mempty)])

relationFalse :: (MonadIO m, Stream.MonadAsync m) => StreamRelation m
relationFalse = StreamRelation mempty (Stream.fromList [])

tuplesHashSet :: MonadIO m => Stream m RelationTuple -> m (HS.HashSet RelationTuple)
tuplesHashSet =
  Stream.foldr HS.insert mempty

instance Pretty PlanNodeExecutionInfo where
  pretty (ServedFromMemoryCacheExecutionInfo tupCount) =
    "ServedFromMemoryCache:" <+> pretty tupCount <+> "tuples"
  pretty NotExecutedExecutionInfo =
    "NotExecuted"
  pretty (ProcessedTupleCountExecutionInfo tupCount) =
    "ProcessedTupleCount:" <+> pretty tupCount

instance Pretty Attributes where
  pretty attrs = encloseSep "{" "}" "," (map pretty (V.toList (attributesVec attrs)))

instance Pretty RelationTupleSet where
  pretty tupSet = vsep (map pretty (asList tupSet))

instance Pretty RenameAssocs where
  pretty renameSet = hsep (map pretty (S.toList renameSet))

instance Pretty Attribute where
  pretty attr = pretty (attributeName attr) <+> pretty (atomType attr)

instance Pretty RelationTuple where
  pretty tup = pretty (tupleAttributes tup) <+> vsep (map (indent 4 . pretty) (V.toList (tupleAtoms tup)))

instance Pretty a => Pretty (AttributeExprBase a) where
  pretty (AttributeAndTypeNameExpr attrName tCons a) =
    pretty attrName <+> pretty tCons <+> pretty a
  pretty (NakedAttributeExpr attrName) = pretty attrName

instance (Pretty at, Pretty a) => Pretty (TupleExprsBase at a) where
  pretty (TupleExprs a tupleExprs) =
    pretty a <+> vsep (map pretty tupleExprs)

instance (Pretty at, Pretty a) => Pretty (TupleExprBase at a) where
  pretty (TupleExpr attrAtomMap) =
    "TupleExpr" <+> indent 4 (hsep (map prettyMap (M.toList attrAtomMap)))
    where
      prettyMap (attrName, atomExpr) =
        pretty attrName <> ": " <> pretty atomExpr

instance (Pretty at, Pretty a) => Pretty (AtomExprBase at a) where
  pretty atomExpr =
    case atomExpr of
      AttributeAtomExpr attrName ->
        "AttributeAtomExpr" <+> pretty attrName
      SubrelationAttributeAtomExpr attrName subAttrName ->
        "SubrelationAttributeAtomExpr" <+> pretty attrName <+> pretty subAttrName
      NakedAtomExpr atom ->
        "NakedAtomExpr" <+> pretty atom
      FunctionAtomExpr fname fargs marker ->
        "FunctionAtomExpr" <+> pretty fname <+> parens (pretty fargs) <+> pretty marker
      RelationAtomExpr relExpr ->
        "RelationAtomExpr" <+> pretty relExpr
      IfThenAtomExpr if' then' else' ->
        "IfThenAtomExpr" <+> pretty if' <+> pretty then' <+> pretty else'
      ConstructedAtomExpr dConsName atomExprs marker ->
        "ConstructedAtomExpr" <+> pretty dConsName <+> pretty atomExprs <+> pretty marker

instance Pretty AttributeNames where
  pretty names = "{" <+> pretty (T.intercalate ", " (S.toList names)) <+> "}"

instance (Pretty at, Pretty a) => Pretty (RelationalExprBase at a) where
  pretty relExpr =
    case relExpr of
      MakeRelationFromExprs mAttrExprs tupExprs ->
        "MakeRelationFromExprs" <+> pretty mAttrExprs <+> pretty tupExprs
      MakeStaticRelation attrs tupSet ->
        "MakeStaticRelation" <+> pretty attrs <+> pretty tupSet
      ExistingRelation _rel ->
        "ExistingRelation"
      RelationVariable rvName marker ->
        "RelationVariable" <+> pretty rvName <+> pretty marker
      RelationValuedAttribute attrName ->
        "RelationValuedAttribute" <+> pretty attrName
      Project attrNames expr ->
        "Project" <+> pretty attrNames <+> pretty expr
      Union exprA exprB ->
        "Union" <+> pretty exprA <+> pretty exprB
      Join exprA exprB ->
        "Join" <+> pretty exprA <+> pretty exprB
      Rename renames expr ->
        "Rename" <+> pretty renames <+> pretty expr
      Difference exprA exprB ->
        "Difference" <+> pretty exprA <+> pretty exprB
      Group attrNames groupAttr expr ->
        "Group" <+> pretty attrNames <+> pretty groupAttr <+> pretty expr
      Ungroup attrName expr ->
        "Ungroup" <+> pretty attrName <+> pretty expr
      Restrict predExpr expr ->
        "Restrict" <+> pretty predExpr <+> pretty expr
      Equals exprA exprB ->
        "Equals" <+> pretty exprA <+> pretty exprB
      NotEquals exprA exprB ->
        "NotEquals" <+> pretty exprA <+> pretty exprB
      Extend extendExpr expr ->
        "Extend" <+> pretty extendExpr <+> pretty expr
      With withs expr ->
        "With" <+> pretty withs <+> pretty expr

instance (Pretty at, Pretty a) => Pretty (ExtendTupleExprBase at a) where
  pretty (AttributeExtendTupleExpr attrName atomExpr) =
    pretty attrName <+> pretty atomExpr
  
instance Pretty a => Pretty (WithNameExprBase a) where
  pretty (WithNameExpr rvName marker) = "WithNameExpr" <+> pretty rvName <+> pretty marker

instance Pretty a => Pretty (AttributeNamesExprBase a) where
  pretty (AttributeNames attrNameSet) = "AttributeNames" <+> vsep (map pretty (S.toList attrNameSet))
  pretty (InvertedAttributeNames attrNameSet) = "InvertedAttributeNames" <+> vsep (map pretty (S.toList attrNameSet))
  pretty (UnionAttributeNames namesA namesB) =
    "UnionAttributeNames" <+> parens (pretty namesA) <+> parens (pretty namesB)
  pretty (IntersectAttributeNames namesA namesB) =
    "IntersectAttributeNames" <+> parens (pretty namesA) <+> parens (pretty namesB)
  pretty (RelationalExprAttributeNames expr) =
    "RelationalExprAttributeNames" <+> pretty expr
                                                                                  

instance Pretty TypeConstructor where
  pretty (ADTypeConstructor tConsName []) =
    pretty tConsName
  pretty (ADTypeConstructor tConsName tArgs) =
    parens (pretty tConsName <+> vsep (map pretty tArgs))
  pretty (PrimitiveTypeConstructor tConsName _) =
    pretty tConsName
  pretty (RelationAtomTypeConstructor attrExprs) =
    parens (vsep (map pretty attrExprs))
  pretty (TypeVariable tVarName) =
    pretty tVarName
  
instance Pretty AtomType where
  pretty aType = pretty (show aType)

instance Pretty Atom where
  pretty atom = pretty (show atom)

instance (Pretty at, Pretty a) => Pretty (RestrictionPredicateExprBase at a) where
  pretty x =
    case x of
      TruePredicate -> "True"
      AndPredicate exprA exprB ->
        "And" <+> parens (pretty exprA) <+> parens (pretty exprB)
      OrPredicate exprA exprB ->
        "Or" <+> parens (pretty exprA) <+> parens (pretty exprB)
      NotPredicate expr ->
        "Not" <+> parens (pretty expr)
      RelationalExprPredicate expr ->
        "RelationalExpr" <+> pretty expr
      AtomExprPredicate atomExpr ->
        "AtomExpr" <+> pretty atomExpr
      AttributeEqualityPredicate attrName atomExpr ->
        "AttributeEquality" <+> pretty attrName <+> pretty atomExpr

--instance Pretty a => Pretty (ExtendTupleExprBase a) where
  

instance Pretty GraphRefTransactionMarker where
  pretty (TransactionMarker tid) = "TransactionId" <+> pretty (U.toText tid)
  pretty UncommittedContextMarker = "Uncomitted"

renderPretty :: (Show a, Pretty t, Pretty a) => RelExprExecPlanBase a t -> T.Text
renderPretty = renderStrict . layoutPretty defaultLayoutOptions . pretty
