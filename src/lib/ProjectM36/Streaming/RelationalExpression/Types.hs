{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, DeriveGeneric #-}
module ProjectM36.Streaming.RelationalExpression.Types where
import ProjectM36.Base
import ProjectM36.RelationalExpression.Types (ExtendTupleProcessor)
import ProjectM36.Relation (RestrictionFilter)

import qualified Data.Set as S
import Control.Exception
--import Data.Time.Clock (DiffTime)
import GHC.Generics

newtype CacheMissException = CacheMissException FilePath
  deriving Show

instance Exception CacheMissException

type RelExprExecPlan = RelExprExecPlanBase () ()

type GraphRefRelExprExecPlan = RelExprExecPlanBase GraphRefTransactionMarker ()

type PostExecutionGraphRefRelExprExecPlan = RelExprExecPlanBase GraphRefTransactionMarker PlanNodeExecutionInfo


data PlanNodeExecutionInfo =
  ServedFromMemoryCacheExecutionInfo Int |
  NotExecutedExecutionInfo |
  ProcessedTupleCountExecutionInfo Int
  deriving (Show, Eq, Generic)

  
  --this will become more useful once we have multiple join strategies, etc.
-- a: transaction marker
-- t: collected execution information as the graph is evaluated
-- add read from parquet or CSV file which could be added to the db dir via CoW after validation
data RelExprExecPlanBase marker execInfo =
  -- | Read relvar expr from transaction graph to generate tuple stream.
  -- Instead of locking cache entries during plans so that the entry is not ejected before the plan can run (race condition), the plan can point to a cache entry, but if the entry no longer exists, then the plan must provide an alternative solution.

--  ReadExprFromTransGraph RelVarName a |
  -- | Read tuples from a tuple set cache.
--  StreamTuplesFromCacheFilePlan Attributes FilePath execInfo (RelationalExprBase marker) |
  -- | Read tuples from memory. -- TODO: do we need this even if we have caching?
--  ReadTuplesFromMemoryPlan Attributes RelationTupleSet execInfo |
  -- | Alternative plans in case of failure. For example, the first node in the list may be to read from a cache file but the cache has since deleted the entry, so we proceed with an alternative. This is not a node to use for otherwise fatal errors.
--  AlternativePlan (RelExprExecPlanBase a t) (NE.NonEmpty (RelExprExecPlanBase a t)) t |
  -- | Run all the nodes simultaneously and return the results from the node that returns results first.
  -- RacePlan (RelExprExecPlanBase a t) (NE.NonEmpty (RelExprExecPlanBase a t)) t |
                       
                       RestrictTupleStreamPlan RestrictionFilter (RestrictionPredicateExprBase AttributeNames marker) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) | -- include compiled mode for stream execution and ADT version for planning printer
                       ProjectTupleStreamPlan Attributes (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       RenameTupleStreamPlan (S.Set (AttributeName, AttributeName)) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       GroupTupleStreamPlan Attributes AttributeName (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       UngroupTupleStreamPlan AttributeName (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       ExtendTupleStreamPlan ExtendTupleProcessor (ExtendTupleExprBase AttributeNames marker) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       RelationValuedAttributeStreamPlan Attribute execInfo (RelationalExprBase AttributeNames marker) | 
                       
                       UnionTupleStreamsPlan (RelExprExecPlanBase marker execInfo) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) | -- ^ no uniquification implied with Union, if it's needed, planner needs to add it
                       NaiveJoinTupleStreamsPlan (RelExprExecPlanBase marker execInfo) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       DifferenceTupleStreamsPlan (RelExprExecPlanBase marker execInfo) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       EqualTupleStreamsPlan (RelExprExecPlanBase marker execInfo) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       NotEqualTupleStreamsPlan (RelExprExecPlanBase marker execInfo) (RelExprExecPlanBase marker execInfo) execInfo (RelationalExprBase AttributeNames marker) |
                       
                       MakeStaticRelationPlan Attributes RelationTupleSet execInfo |
                       -- TODO: ideally, the planner would create a new structure which extracts all necessary context so that we don't need to pass the entire transaction graph to execute MakeRelationFromExprsPlan
                       MakeRelationFromExprsPlan (Maybe [AttributeExprBase marker]) (TupleExprsBase AttributeNames marker) execInfo |
                       ExistingRelationPlan Relation execInfo |
                       UniqueifyTupleStreamPlan (RelExprExecPlanBase marker execInfo) execInfo -- ^ handy uniqueifier for cases when we know the sub-plan could include duplicates
  deriving (Functor, Foldable, Traversable)
