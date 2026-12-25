-- | 事実・方針の詳細（設計書 11.7、FR-HIS-004）。
module Interface.Presenter.Book.Listing.Record.Fact
    ( factDetail
    , policyDetail
    )
where

import Data.Maybe (maybeToList)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Shared.Money (RoundingMethod (..))
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (factKindTokens, tokenOf)
import Interface.Presenter.Book.Listing.Common

import Domain.Fact qualified as Fact
import Domain.Policy qualified as Policy


factDetail :: Language -> BookState -> Fact.BusinessEvent -> [Text]
factDetail lang state fact =
    pairs lang $
        [ (KindColumn, tokenOf factKindTokens (Fact.kind content))
        , (DateColumn, T.show (Fact.occurredOn (Fact.dates content)))
        , (LabelColumn, Fact.description content)
        , (AmountColumn, yen (Fact.amount content))
        ,
            ( CounterpartyColumn
            , orNone lang (displayCounterpartyIn (bookCounterparties state)) (Fact.counterparty content)
            )
        ]
            <> [(ItemsColumn, item) | item <- Fact.items content]
            <> [(ContractColumn, c) | c <- maybeToList (Fact.contract content)]
            <> [ (RevisionColumn, T.show (Fact.revisionNumber (Fact.currentRevision fact)))
               , (KnownColumn, knownDay (Fact.revisionKnownOn (Fact.currentRevision fact)))
               ]
    where
        content = Fact.revisionContent (Fact.currentRevision fact)


policyDetail :: Language -> Policy.PolicyVersion -> [Text]
policyDetail lang version =
    pairs
        lang
        [ (FromColumn, T.show (Policy.versionEffectiveFrom version))
        ,
            ( TransitionItem
            , say lang case Policy.policyTransition content of
                Policy.Prospective -> ProspectiveValue
                Policy.Retrospective -> RetrospectiveValue
            )
        ,
            ( RoundingItem
            , say lang case Policy.policyRounding content of
                Down -> RoundDownValue
                Up -> RoundUpValue
                HalfUp -> RoundHalfUpValue
                HalfEven -> RoundHalfEvenValue
            )
        , (ThresholdItem, yen (Policy.capitalizationThreshold content))
        , (DecisionRulesItem, T.show (maybe 0 length (Policy.policyRules content)))
        , (ReasonColumn, reasonToText (Policy.versionReason version))
        ]
    where
        content = Policy.versionContent version
