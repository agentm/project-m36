{-# LANGUAGE TemplateHaskell, FlexibleInstances, FlexibleContexts, TypeApplications, DeriveGeneric, DeriveAnyClass, TypeFamilies, RankNTypes #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
-- | Invoke an LLM to drive database optimization.
module ProjectM36.Optimizer.LLM where
import ProjectM36.Optimizer.Types
import ProjectM36.Base
import ProjectM36.Base.Json ()
import ProjectM36.Streaming.RelationalExpression.Types
import ProjectM36.Streaming.RelationalExpression.Json ()

import Data.Shroom.Class.TH (deriveDescribable)
import Data.Shroom.Class (Surveyable, Property, Describable(..))
import Control.Monad.Prompt
import Data.Aeson (FromJSON, ToJSON)
import Data.Aeson.Text (encodeToLazyText)
import Data.OpenApi (ToSchema, declareNamedSchema, declareSchemaRef, type_, OpenApiType(..), properties, enum_, required, items, Referenced(..), NamedSchema(..), oneOf, binarySchema, OpenApiItems(..), minItems, maxItems)
import Data.Proxy
import Data.Scientific
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.UUID (UUID)
import Data.Time.Clock (UTCTime, NominalDiffTime)
import Data.Function ((&))
import Control.Lens.Operators ((?~), (.~))
import qualified Data.HashMap.Strict.InsOrd.Compat as InsOrd
import GHC.Generics
import Data.Void
import qualified Data.Text.Lazy as TL

instance ToJSON SuggestionReason
instance FromJSON SuggestionReason
instance ToSchema SuggestionReason

instance ToJSON OptimizerSuggestion
instance FromJSON OptimizerSuggestion
instance ToSchema OptimizerSuggestion

instance (ToSchema attrNames, ToSchema a) => ToSchema (RelationalExprBase attrNames a)
instance (ToSchema attrNames, ToSchema a) => ToSchema (TupleExprsBase attrNames a)
instance (ToSchema attrNames, ToSchema a) => ToSchema (RestrictionPredicateExprBase attrNames a)
instance (ToSchema attrNames, ToSchema a) => ToSchema (ExtendTupleExprBase attrNames a)
instance ToSchema a => ToSchema (AttributeExprBase a)
instance ToSchema a => ToSchema (WithNameExprBase a)
instance ToSchema Attributes
instance ToSchema RelationTupleSet
instance ToSchema Relation
instance (ToSchema attrNames, ToSchema a) => ToSchema (TupleExprBase attrNames a)
instance (ToSchema attrNames, ToSchema a) => ToSchema (AtomExprBase attrNames a)
instance ToSchema (TypeConstructorBase ())
instance ToSchema Attribute
instance ToSchema RelationTuple
instance ToSchema AtomType
instance ToSchema a => ToSchema (AttributeNamesExprBase a)
instance ToSchema Atom where
  declareNamedSchema _ = do
    integerAtom    <- declareSchemaRef (Proxy :: Proxy Integer)
    intAtom        <- declareSchemaRef (Proxy :: Proxy Int)
    scientificAtom <- declareSchemaRef (Proxy :: Proxy Scientific)
    doubleAtom     <- declareSchemaRef (Proxy :: Proxy Double)
    textAtom       <- declareSchemaRef (Proxy :: Proxy Text)
    dayAtom        <- declareSchemaRef (Proxy :: Proxy Day)
    dateTimeAtom   <- declareSchemaRef (Proxy :: Proxy UTCTime)
    boolAtom       <- declareSchemaRef (Proxy :: Proxy Bool)
    uuidAtom       <- declareSchemaRef (Proxy :: Proxy UUID)
    relationAtom   <- declareSchemaRef (Proxy :: Proxy Relation)
    exprAtom       <- declareSchemaRef
      (Proxy :: Proxy (RelationalExprBase (AttributeNamesExprBase ()) ()))
    attributeName  <- declareSchemaRef (Proxy :: Proxy AttributeName)

    let branch tag payload =
          mempty
          & type_ ?~ OpenApiObject
          & properties .~ InsOrd.fromList
          [ ("tag", Inline (mempty
                            & type_ ?~ OpenApiString
                            & enum_ ?~ [tag]))
          , ("contents", payload)
          ]
          & required .~ ["tag", "contents"]
        branches =
          [ Inline (branch "IntegerAtom" integerAtom)
          , Inline (branch "IntAtom" intAtom)
          , Inline (branch "ScientificAtom" scientificAtom)
          , Inline (branch "DoubleAtom" doubleAtom)
          , Inline (branch "TextAtom" textAtom)
          , Inline (branch "DayAtom" dayAtom)
          , Inline (branch "DateTimeAtom" dateTimeAtom)
          , Inline (branch "ByteStringAtom" (Inline binarySchema))
          , Inline (branch "BoolAtom" boolAtom)
          , Inline (branch "UUIDAtom" uuidAtom)
          , Inline (branch "RelationAtom" relationAtom)
          , Inline (branch "RelationalExprAtom" exprAtom)
          , Inline (branch "SubrelationFoldAtom"
            (Inline (mempty
             & type_ ?~ OpenApiArray
             & items ?~ OpenApiItemsObject
             (Inline (mempty & oneOf ?~ [relationAtom, attributeName]))
             & minItems ?~ 2
             & maxItems ?~ 2)))
          , Inline (branch "ConstructedAtom"
            (Inline (mempty & type_ ?~ OpenApiArray)))
          ]

    pure $ NamedSchema (Just "Atom") $
      mempty & oneOf ?~ branches

-- | Represent the state of the database related to a specific set of queries. The output of the LLM is a set of suggestions which the database may choose to implement.
data OptimizerLLMContext =
  OptimizerLLMContext {
  relExprPlan :: PostExecutionGraphRefRelExprExecPlan 
--  previousRelExprPlan :: Maybe PostExecutionGraphRefRelExprExecPlan
                      }
  deriving (Generic, ToJSON)
  -- current (dumb) plan
  -- related cache representations

instance Describable NominalDiffTime where
  describeType _ = "The duration in milliseconds."
    
$(deriveDescribable ''PinnedRelationalExpr)
$(deriveDescribable ''SuggestionReason)
$(deriveDescribable ''OptimizerSuggestion)

instance Surveyable OptimizerSuggestion where
  type Property OptimizerSuggestion = Void

instance Promptable OptimizerSuggestion
  
llmContextAsPrompt :: OptimizerLLMContext -> Text
llmContextAsPrompt ctx = TL.toStrict $
  "You are a database management system's query optimizer. You will receive query and database context relevant to making decisions about how to run the query.\n" <>
  encodeToLazyText ctx
  
