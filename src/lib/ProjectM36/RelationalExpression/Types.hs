{-# LANGUAGE RankNTypes, GeneralizedNewtypeDeriving #-}
module ProjectM36.RelationalExpression.Types where
import ProjectM36.Base
import ProjectM36.Error
import ProjectM36.Relation (ContextTuples)
import ProjectM36.TransactionGraph.Types
import ProjectM36.DatabaseContext.Types
import ProjectM36.ScriptSession
import ProjectM36.AccessControlList

import Data.Functor.Identity
import Control.Monad.Reader (ReaderT, runReaderT, asks)
import Control.Monad.Except (ExceptT, runExceptT, MonadError)
import qualified Data.Map as M
import Control.Monad.RWS.Strict (RWST, MonadReader, MonadState, MonadIO)

newtype GraphRefRelationalExprM a = GraphRefRelationalExprM { _unGraphRefRelationalExprM :: ReaderT GraphRefRelationalExprEnv (ExceptT RelationalError Identity) a }
 deriving (Monad, MonadReader GraphRefRelationalExprEnv, Applicative, Functor, MonadError RelationalError)

-- | The context is optionally passed down along in cases where the current context is uncommitted.
data GraphRefRelationalExprEnv =
  GraphRefRelationalExprEnv {
  gre_context :: Maybe DatabaseContext,
  gre_graph :: TransactionGraph,
  gre_extra :: Maybe (Either RelationTuple Attributes)
  }

data DatabaseContextEvalState = DatabaseContextEvalState {
  dbc_context :: DatabaseContext,
  dbc_accum :: M.Map ResultAccumName ResultAccum
  }

type NormalizeRelationalExprF = DatabaseContext -> TransactionGraph -> RelationalExprBase (AttributeNamesExprBase ()) () -> Either RelationalError NormalizedRelationalExpr
  
data DatabaseContextEvalEnv = DatabaseContextEvalEnv
  { dce_transId :: TransactionId, -- ^ parent transaction id
    dce_graph :: TransactionGraph,
    dce_dbcfuncutils :: DatabaseContextFunctionUtils,
    dce_normalizeRelationalExpr :: NormalizeRelationalExprF,
    dce_checkConstraints :: CheckConstraints
  }

newtype DatabaseContextEvalMonad a = DatabaseContextEvalMonad { _unDatabaseContextEvalMonad :: RWST DatabaseContextEvalEnv () DatabaseContextEvalState (ExceptT RelationalError Identity) a }
  deriving (Monad, MonadReader DatabaseContextEvalEnv, Applicative, Functor, MonadError RelationalError, MonadState DatabaseContextEvalState)

newtype DatabaseContextIOEvalMonad a = DatabaseContextIOEvalMonad { _unDatabaseContextIOEvalMonad :: RWST DatabaseContextIOEvalEnv () DatabaseContextEvalState (ExceptT RelationalError IO) a }
  deriving (Monad, MonadReader DatabaseContextIOEvalEnv, Applicative, Functor, MonadError RelationalError, MonadState DatabaseContextEvalState, MonadIO)

--used to eval relationalexpr
type RelationalExprM a = ReaderT RelationalExprEnv (ExceptT RelationalError Identity) a

-- we need to pass around a higher level RelationTuple and Attributes in order to solve #52
data RelationalExprEnv = RelationalExprEnv {
  re_context :: DatabaseContext, 
  re_graph :: TransactionGraph,
  re_extra :: Maybe (Either RelationTuple Attributes)
  }

type ResultAccumName = StringType

type ResultAccumFunc = (RelationTuple -> Relation -> Relation) -> Relation -> Relation

data ResultAccum = ResultAccum { resultAccumFunc :: ResultAccumFunc,
                                 resultAccumResult :: Relation
                                 }

data DatabaseContextIOEvalEnv = DatabaseContextIOEvalEnv
  { dbcio_transId :: TransactionId, -- ^ parent transaction ID
    dbcio_graph :: TransactionGraph,
    dbcio_mScriptSession :: Maybe ScriptSession,
    dbcio_roleId :: RoleId,
    resolveRoleNameACL :: forall x. AccessControlList RoleName x -> IO (Either RelationalError (AccessControlList RoleId x)),
    dbcio_mModulesDirectory :: Maybe FilePath, -- ^ when running in persistent mode, this must be a Just value to a directory containing .o/.so/.dynlib files which the user has placed there for access to compiled functions
    dbcio_dbcfunctionUtils :: DatabaseContextFunctionUtils,
    dbcio_normalizeRelationalExpr :: NormalizeRelationalExprF
  }

freshGraphRefRelationalExprEnv :: Maybe DatabaseContext -> TransactionGraph -> GraphRefRelationalExprEnv
freshGraphRefRelationalExprEnv mctx graph = GraphRefRelationalExprEnv {
  gre_context = mctx,
  gre_graph = graph,
  gre_extra = Nothing
  }

runGraphRefRelationalExprM :: GraphRefRelationalExprEnv -> GraphRefRelationalExprM a -> Either RelationalError a
runGraphRefRelationalExprM env (GraphRefRelationalExprM m) = runIdentity (runExceptT (runReaderT m env))

gfGraph :: GraphRefRelationalExprM TransactionGraph
gfGraph = asks gre_graph

envContext :: RelationalExprEnv -> DatabaseContext
envContext = re_context

type CheckConstraints =
  NormalizeRelationalExprF -> DatabaseContext -> TransactionId -> TransactionGraph -> Either RelationalError ()

noCheckConstraints :: CheckConstraints
noCheckConstraints _n _ctx _tid _g = pure ()

instance Show RelationalExprEnv where
  show e@RelationalExprEnv{} = "RelationalExprEnv " ++ show (re_extra e)


mkRelationalExprEnv :: DatabaseContext -> TransactionGraph -> RelationalExprEnv
mkRelationalExprEnv ctx graph =
  RelationalExprEnv
  { re_context = ctx,
    re_graph = graph,
    re_extra = Nothing }

type ExtendTupleProcessor = (Attributes, RelationTuple -> ContextTuples -> Either RelationalError RelationTuple)
