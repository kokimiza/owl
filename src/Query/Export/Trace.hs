-- | 追跡情報の出力（FR-EXP-004）
module Query.Export.Trace
    ( traceExport
    , traceValues
    , reachableFrom
    , relationCode
    , labelText
    , nodeValue
    , nodeStatusValue
    , gapValue
    , edgeValue
    )
where

import Data.Set (Set)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Management.Tags (Occurrence (..))
import Domain.Shared.Reason (reasonToText)
import Query.Export.Decision
import Query.Export.Document
import Query.Export.Node
import Query.Export.Value
import Query.Traceability
    ( Edge (..)
    , Gap (..)
    , NodeLabel (..)
    , NodeRef (..)
    , NodeStatus (..)
    , NodeSummary (..)
    , RelationKind (..)
    , TraceProjection
    , TxRef (..)
    , projectionEdges
    , projectionNodes
    )


-- 追跡情報（FR-EXP-004） -----------------------------------------------------

traceExport :: ExportScope -> Maybe NodeRef -> TraceProjection -> ExportDocument
traceExport scope start projection =
    ExportDocument {
        documentKind = "trace"
        , documentFormat = ExportJson
        , documentTable = Nothing
        , documentJson =
            Just
                ( envelope
                    "trace"
                    scope
                    omissions
                    [("nodes", ValueList nodes), ("edges", ValueList edges)]
                )
        , documentText = Nothing
        , documentRows = Nothing
        , documentOmissions = omissions
        }
    where
        omissions = [OmissionEvidenceOriginals, OmissionRecordDetails]
        (nodes, edges) = traceValues scope start projection


traceValues :: ExportScope -> Maybe NodeRef -> TraceProjection -> ([ExportValue], [ExportValue])
traceValues scope start projection = (map nodeValue keptNodes, map edgeValue keptEdges)
    where
        allNodes = Map.elems (projectionNodes projection)
        allEdges = projectionEdges projection
        reachable = case start of
            Nothing -> Set.fromList (map summaryRef allNodes)
            Just root -> reachableFrom root allEdges
        rangedEdges =
            [ edge
            | edge <- allEdges
            , edgeFrom edge `Set.member` reachable
            , edgeTo edge `Set.member` reachable
            , rangeWanted (edgeEffectiveOn edge)
            ]
        rangeWanted = case (scopeFrom scope, scopeTo scope) of
            (Nothing, Nothing) -> const True
            _ -> maybe False (inRange scope)
        keptEdges = rangedEdges
        endpoints =
            Set.fromList (concatMap (\edge -> [edgeFrom edge, edgeTo edge]) keptEdges)
        keptNodes =
            [ summary
            | summary <- allNodes
            , summaryRef summary `Set.member` reachable
            , case (scopeFrom scope, scopeTo scope) of
                (Nothing, Nothing) -> True
                _ ->
                    summaryRef summary `Set.member` endpoints
                        || maybe False (inRange scope) (summaryDate summary)
            ]


reachableFrom :: NodeRef -> [Edge] -> Set NodeRef
reachableFrom root edges = go (Set.singleton root) [root]
    where
        neighbours =
            Map.fromListWith
                (<>)
                (concatMap (\edge -> [(edgeFrom edge, [edgeTo edge]), (edgeTo edge, [edgeFrom edge])]) edges)
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh =
                    [ neighbour
                    | neighbour <- Map.findWithDefault [] next neighbours
                    , Set.notMember neighbour seen
                    ]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


relationCode :: RelationKind -> Text
relationCode = \case
    EvidencedBy -> "evidenced-by"
    ObservedFrom -> "observed-from"
    Identifies -> "identifies"
    DuplicateOf -> "duplicate-of"
    DerivedFrom -> "derived-from"
    Recognizes -> "recognizes"
    Measures -> "measures"
    Settles -> "settles"
    Returns -> "returns"
    Refunds -> "refunds"
    RelatedTo -> "related-to"
    Modifies -> "modifies"
    Allocates -> "allocates"
    Clears -> "clears"
    ReconcilesWith -> "reconciles-with"
    Reverses -> "reverses"
    TakesBack -> "takes-back"
    Corrects -> "corrects"
    Supersedes -> "supersedes"
    ContributesTo -> "contributes-to"
    AppliesPolicy -> "applies-policy"
    BelongsTo -> "belongs-to"
    PostsTo -> "posts-to"


-- | 節点の名前。判断は種類と処理の符号（言語に依らない値）。
labelText :: NodeLabel -> Text
labelText = \case
    NamedLabel label -> label
    DecisionLabel kind treatment -> decisionKindCode kind <> " " <> treatmentCode treatment


nodeValue :: NodeSummary -> ExportValue
nodeValue summary =
    ValueObject
        [ ("id", text (nodeRefId (summaryRef summary)))
        , ("display_id", text (nodeRefDisplay (summaryRef summary)))
        , ("kind", text (nodeKindCode (summaryKind summary)))
        , ("label", text (labelText (summaryLabel summary)))
        , ("amount_minor", maybeText (moneyMinor <$> summaryAmount summary))
        , ("currency", maybeText (currencyText <$> summaryAmount summary))
        , ("date", maybeDay (summaryDate summary))
        , ("status", nodeStatusValue (summaryStatus summary))
        , ("recorded_tx", maybeText (idText . txRefId <$> summaryRecordedIn summary))
        , ("gaps", ValueList (map gapValue (summaryGaps summary)))
        ]


nodeStatusValue :: NodeStatus -> ExportValue
nodeStatusValue = \case
    NodeActive -> status "active" []
    NodeDraft -> status "draft" []
    NodePosted -> status "posted" []
    NodeCancelled reason -> status "cancelled" [("reason", text (reasonToText reason))]
    NodeSuperseded by reason ->
        status
            "superseded"
            [ ("superseded_by", text (nodeRefId by))
            , ("reason", maybeText (reasonToText <$> reason))
            ]
    NodeWithdrawn reason -> status "withdrawn" [("reason", text (reasonToText reason))]
    NodeRetracted reason -> status "retracted" [("reason", text (reasonToText reason))]
    NodeReopened reason -> status "reopened" [("reason", text (reasonToText reason))]
    NodeInactive reason -> status "inactive" [("reason", text (reasonToText reason))]
    NodeMissing -> status "missing" []
    where
        status code' fields = ValueObject (("code", text code') : fields)


gapValue :: Gap -> ExportValue
gapValue = \case
    NoDecision -> gap "no-decision" []
    RecurrenceWithoutDecision occurrence ->
        gap
            "recurrence-without-decision"
            [ ("recurring", text (idText (occurrenceRecurring occurrence)))
            , ("day", text (T.show (occurrenceDay occurrence)))
            ]
    ScheduleWithoutDecision contract ->
        gap "schedule-without-decision" [("contract", text (idText contract))]
    NoFact -> gap "no-fact" []
    NoPolicy -> gap "no-policy" []
    NoCalculation -> gap "no-calculation" []
    EvidenceMissing -> gap "evidence-missing" []
    EvidenceWaived kind reason ->
        gap
            "evidence-waived"
            [ ("waiver_kind", text (T.pack (show kind)))
            , ("reason", text (reasonToText reason))
            ]
    EvidenceFileMissing -> gap "evidence-file-missing" []
    EvidenceFileAltered -> gap "evidence-file-altered" []
    EvidenceNotChecked -> gap "evidence-not-checked" []
    DanglingReferenceGap ref -> gap "dangling-reference" [("reference", text (nodeRefId ref))]
    TxUnknown -> gap "tx-unknown" []
    UnexplainedAmount amount ->
        gap
            "unexplained-amount"
            [ ("amount_minor", text (moneyMinor amount))
            , ("currency", text (currencyText amount))
            ]
    ContributionsNotReproduced -> gap "contributions-not-reproduced" []
    where
        gap code' fields = ValueObject (("code", text code') : fields)


edgeValue :: Edge -> ExportValue
edgeValue edge =
    ValueObject
        [ ("relation", text (relationCode (edgeRelation edge)))
        , ("from", text (nodeRefId (edgeFrom edge)))
        , ("to", text (nodeRefId (edgeTo edge)))
        , ("amount_minor", maybeText (moneyMinor <$> edgeAmount edge))
        , ("currency", maybeText (currencyText <$> edgeAmount edge))
        , ("effective_on", maybeDay (edgeEffectiveOn edge))
        , ("reason", maybeText (reasonToText <$> edgeReason edge))
        , ("recorded_tx", maybeText (idText . txRefId <$> edgeRecordedIn edge))
        , ("ended_tx", maybeText (idText . txRefId <$> edgeEndedIn edge))
        , ("ended_reason", maybeText (reasonToText <$> edgeEndedReason edge))
        , ("active", ValueBool (edgeActive edge))
        ]
