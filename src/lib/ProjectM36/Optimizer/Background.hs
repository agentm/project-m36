{-# LANGUAGE TypeApplications #-}
-- | A DBMS optimizer which does not wait for an invitation to optimize.
module ProjectM36.Optimizer.Background where
import qualified ProjectM36.Optimizer.LLM as LLM
import ProjectM36.Optimizer.Types
import ProjectM36.Streaming.RelationalExpression.Types

import Control.Monad
import Control.Concurrent
import Control.Monad.IO.Class
import Data.Text
import Control.Monad.Prompt.Effect (context, defaultPromptConfig, runPromptResultEff, debugLog)
import Control.Monad.Prompt
import Control.Monad.Prompt.Baikai
import Control.Concurrent.STM
import qualified Data.Text.IO as TIO

data BackgroundOptimizer = BackgroundOptimizer {
  bgo_threadId :: ThreadId,
  bgo_msgQueue :: TBQueue OptimizerMessage
  }

data LLMConfig = LLMConfig { url :: Text,
                             model :: Text,
                             apiKey :: Maybe Text }
                 deriving (Show)

start :: LLMConfig -> IO BackgroundOptimizer
start config = do
  q <- newTBQueueIO 1000
  tid <- forkIO (forever (bgloop q config))
  pure (BackgroundOptimizer { bgo_threadId = tid,
                              bgo_msgQueue = q })

stop :: BackgroundOptimizer -> IO ()
stop opt = killThread (bgo_threadId opt)

data OptimizerMessage = RanGraphRefRelationalExpr PostExecutionGraphRefRelExprExecPlan

-- | Tell the optimizer that some event which might interest it has taken place. If the optimizer is being flooded with messages, then the subsequent messages may be discarded.
notifyOptimizer :: BackgroundOptimizer -> OptimizerMessage -> IO ()
notifyOptimizer opt msg = do
  void $ atomically $ tryWriteTBQueue (bgo_msgQueue opt) msg

tryWriteTBQueue :: TBQueue a -> a -> STM Bool
tryWriteTBQueue q x = do
    full <- isFullTBQueue q
    if full
      then pure False
      else writeTBQueue q x >> pure True

bgloop :: TBQueue OptimizerMessage -> LLMConfig -> IO ()
bgloop q config = do
  -- TODO: run the LLM prompt to retain LLM context
  backend <- openAICompatBackend (url config) (model config) (apiKey config)
  let promptConfig = defaultPromptConfig { debugLog = Just TIO.putStrLn }
  void $ runPromptResultEff backend promptConfig $ do
    let oneTaskLoop = do
          --read from the job queue
          msg <- liftIO $ atomically $ readTBQueue q
          -- handle the message
          case msg of
            RanGraphRefRelationalExpr postExecPlan -> do
              let ctx = LLM.OptimizerLLMContext {
                    LLM.relExprPlan = postExecPlan
                    }
              context (LLM.llmContextAsPrompt ctx)
              suggestions <- prompt @[OptimizerSuggestion]
              liftIO $ print suggestions
    forever oneTaskLoop
