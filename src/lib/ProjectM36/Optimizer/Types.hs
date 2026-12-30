{-# LANGUAGE DeriveGeneric #-}
module ProjectM36.Optimizer.Types where
import ProjectM36.Base

import GHC.Generics
import Data.Time.Clock

-- the relational expression can be used as a reason for creating the suggested btree representation

-- | Create the suggested optimization and test that the cost is reduced.
data OptimizerSuggestion = AddBtreeSuggestion PinnedRelationalExpr SuggestionReason  
                       -- RemoveBtreeSuggestion PinnedRelationalExpr SuggestionReason
  deriving (Generic, Show)                         

-- | Explains why the optimization suggestion was made.
data SuggestionReason = TestIfFasterThanMsReason PinnedRelationalExpr NominalDiffTime |
                        -- ^ Test if creation of the representation serves this pinned query faster than x. If it does, retain it.
                        ObviousImprovementReason
     deriving (Generic, Show)
