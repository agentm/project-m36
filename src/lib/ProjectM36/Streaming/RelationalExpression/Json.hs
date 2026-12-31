{-# LANGUAGE FlexibleInstances, TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
-- | Aeson instances for serialization to AI.
module ProjectM36.Streaming.RelationalExpression.Json where
import ProjectM36.Base
import ProjectM36.Streaming.RelationalExpression.Types
import ProjectM36.Base.Json ()
import ProjectM36.Attribute as A
import ProjectM36.TupleSet as TS
import ProjectM36.Relation as R

import Data.Aeson as A
import Data.Text (Text)
import qualified Data.Map as M

instance ToJSON info => ToJSON (RelExprExecPlanBase GraphRefTransactionMarker info) where
  toJSON plan =
    case plan of
      RestrictTupleStreamPlan _filter rpredicate subPlan _info _orig ->
        object [ "type" .= ("RestrictTupleStreamPlan" :: Text),
                 "predicate" .= rpredicate,
                 "subPlan" .= subPlan ]
      ProjectTupleStreamPlan attrs subPlan _info _orig ->
        object [ "type" .= ("ProjectTupleStreamPlan" :: Text),
                 "attributes" .= attrs,
                 "subPlan" .= subPlan ]
      RenameTupleStreamPlan renameSet subPlan _info _orig ->
        object [ "type" .= ("RenameTupleStreamPlan" :: Text),
                 "attributes" .= renameSet,
                 "subPlan" .= subPlan ]
      GroupTupleStreamPlan attrs groupAttr subPlan _info _orig ->
        object [ "type" .= ("GroupTupleStreamPlan" :: Text),
                 "attributes" .= attrs,
                 "groupAttribute" .= groupAttr,
                 "subPlan" .= subPlan ]
      UngroupTupleStreamPlan ungroupAttr subPlan _info _orig ->
        object [ "type" .= ("UngroupTupleStreamPlan" :: Text),
                 "attribute" .= ungroupAttr,
                 "subPlan" .= subPlan ]
      ExtendTupleStreamPlan _extTupleProc extendExpr subPlan _info _orig ->
        object [ "type" .= ("ExtendTupleStreamPlan" :: Text),
                 "extendExpression" .= extendExpr,
                 "subPlan" .= subPlan ]
      RelationValuedAttributeStreamPlan attr _info _orig ->
        object [ "type" .= ("RelationValuedAttribtueStreamPlan" :: Text),
                 "attribute" .= attr ]
      UnionTupleStreamsPlan planA planB _info _orig ->
        object [ "type" .= ("UnionTupleStreamsPlan" :: Text),
                 "subPlanA" .= planA,
                 "subPlanB" .= planB ]
      NaiveJoinTupleStreamsPlan planA planB _info _orig ->
        object [ "type" .= ("NaiveJoinTupleStreamsPlan" :: Text),
                 "subPlanA" .= planA,
                 "subPlanB" .= planB ]
      DifferenceTupleStreamsPlan planA planB _info _orig ->
        object [ "type" .= ("DifferenceTupleStreamsPlan" :: Text),
                 "subPlanA" .= planA,
                 "subPlanB" .= planB ]
      EqualTupleStreamsPlan planA planB _info _orig ->
        object [ "type" .= ("EqualTupleStreamsPlan" :: Text),
                 "subPlanA" .= planA,
                 "subPlanB" .= planB ]
      NotEqualTupleStreamsPlan planA planB _info _orig ->
        object [ "type" .= ("NotEqualTupleStreamsPlan" :: Text),
                 "subPlanA" .= planA,
                 "subPlanB" .= planB ]
      MakeStaticRelationPlan attrs tupset _info ->
        object [ "type" .= ("MakeStaticRelationPlan" :: Text),
                 "arity" .= A.arity attrs,
                 "cardinality" .= TS.cardinality tupset ]
      MakeRelationFromExprsPlan mAttrExprs (TupleExprs _ tupleExprs) _info ->
        object [ "type" .= ("MakeRelationFromExprsPlan" :: Text),
                 "cardinality" .= length tupleExprs,
                 "arity" .= case mAttrExprs of
                              Just attrExprs -> length attrExprs
                              Nothing -> --fish in tupleExprs
                                case tupleExprs of
                                  [] -> -1
                                  (TupleExpr tupExprMap:_) -> M.size tupExprMap ]
      ExistingRelationPlan rel _info ->
        object [ "type" .= ("ExistingRelationPlan" :: Text),
                 "arity" .= R.arity rel,
                 "cardinality" .= case R.cardinality rel of
                                    Finite c -> c
                                    _ -> -1
               ]
      UniqueifyTupleStreamPlan subPlan _orig ->
        object [ "type" .= ("UniqueifyTupleStreamPlan" :: Text),
                 "subPlan" .= subPlan ]

instance ToJSON PlanNodeExecutionInfo where
  toJSON infoRec =
    object ["duration_seconds" .= realToFrac @_ @Double (duration infoRec),
            "from_memory_cache" .= fromMemoryCache infoRec ]
    
