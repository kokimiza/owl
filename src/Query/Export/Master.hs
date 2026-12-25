-- | 帳簿・科目・取引先・事業所・証憑の出力
module Query.Export.Master
    ( bookValue
    , accountValue
    , counterpartyValue
    , officeValue
    , evidenceValue
    )
where

import Data.Foldable (toList)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (BookState, bookIdentity)
import Domain.Book.Account
    ( Account
    , accountId
    , accountType
    , code
    , contra
    , name
    , openItem
    , parent
    , postable
    , reconcilable
    , status
    , subaccountCode
    , subaccountId
    , subaccountName
    , subaccountRequirement
    , subaccountStatus
    , subaccountsOf
    )
import Domain.Book.Settings
    ( BookInput (..)
    , Entity (..)
    , bookContents
    , bookId
    )
import Domain.Evidence
    ( DocumentFields (..)
    , Evidence
    , FieldReading (..)
    , artifactId
    , artifactMediaType
    , artifactOriginalName
    , artifactSize
    , contentHash
    , documentKindCode
    , evidenceCounterparty
    , evidenceId
    , evidenceKind
    , evidenceStatus
    , originalArtifact
    , readField
    )
import Domain.Master.Counterparty
    ( CounterpartyInput (..)
    , counterpartyContent
    , counterpartyId
    , counterpartyStatus
    , registrationNumberText
    )
import Domain.Master.Office (OfficeInput (..), closedOn, isPrimary, officeContent, officeId)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Query.Export.Document
import Query.Export.Value

import Domain.Book.Account qualified as Account
import Domain.Evidence qualified as Evidence
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.Office qualified as Office


bookValue :: BookState -> ExportValue
bookValue state = case bookIdentity state of
    Nothing -> ValueNull
    Just book ->
        let
            contents = bookContents book
            Entity entityName entityKind = accountingEntity contents
        in
            ValueObject
                [ ("id", text (idText (bookId book)))
                , ("name", text (bookName contents))
                , ("entity_name", text entityName)
                , ("entity_kind", text (T.pack (show entityKind)))
                , ("currency", text (T.show (functionalCurrency contents)))
                , ("time_zone", text (displayTimeZone contents))
                ]


accountValue :: Account -> ExportValue
accountValue account =
    ValueObject
        [ ("id", text (idText (accountId account)))
        , ("code", text (code account))
        , ("name", text (name account))
        , ("type", text (T.toLower (T.pack (show (accountType account)))))
        , ("parent_id", maybeText (idText <$> parent account))
        , ("postable", ValueBool (postable account))
        , ("contra", ValueBool (contra account))
        , ("open_item", ValueBool (openItem account))
        , ("reconcilable", ValueBool (reconcilable account))
        , ("status", text (accountStatusCode (status account)))
        , ("subaccount_requirement", text (T.toLower (T.pack (show (subaccountRequirement account)))))
        ,
            ( "subaccounts"
            , ValueList
                [ ValueObject
                    [ ("id", text (idText (subaccountId sub)))
                    , ("code", text (subaccountCode sub))
                    , ("name", text (subaccountName sub))
                    , ("status", text (accountStatusCode (subaccountStatus sub)))
                    ]
                | sub <- Map.elems (subaccountsOf account)
                ]
            )
        ]
    where
        accountStatusCode = \case
            Account.Active -> "active"
            Account.Inactive _ -> "inactive"


counterpartyValue :: Counterparty.Counterparty -> ExportValue
counterpartyValue counterparty =
    ValueObject
        [ ("id", text (idText (counterpartyId counterparty)))
        , ("name", text (counterpartyName contents))
        , ("kana", maybeText (counterpartyKana contents))
        ,
            ( "registration_number"
            , maybeText (registrationNumberText <$> counterpartyRegistration contents)
            )
        ,
            ( "roles"
            , ValueList
                (map (text . T.toLower . T.pack . show) (toList (counterpartyRoles contents)))
            )
        , ("status", text statusCode)
        ]
    where
        contents = counterpartyContent counterparty
        statusCode = case counterpartyStatus counterparty of
            Counterparty.Active -> "active"
            Counterparty.Inactive _ -> "inactive"


officeValue :: Office.Office -> ExportValue
officeValue office =
    ValueObject
        [ ("id", text (idText (officeId office)))
        , ("name", text (officeName (officeContent office)))
        , ("opened_on", text (dayText (openedOn (officeContent office))))
        , ("closed_on", maybeDay (closedOn office))
        , ("primary", ValueBool (isPrimary office))
        ]


-- | 証憑のメタデータだけ。原本・所在・取得元は出さない。
evidenceValue :: Evidence -> ExportValue
evidenceValue evidence =
    ValueObject
        [ ("id", text (idText (evidenceId evidence)))
        , ("kind", text (documentKindCode (evidenceKind evidence)))
        , ("status", text statusCode)
        , ("counterparty_id", maybeText (idText <$> evidenceCounterparty evidence))
        , ("artifact_id", text (idText (artifactId artifact)))
        , ("original_name", text (artifactOriginalName artifact))
        , ("media_type", text (artifactMediaType artifact))
        , ("size_bytes", integer (artifactSize artifact))
        ,
            ( "hash"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (contentHash evidence)))
                , ("hex", text (digestHex (contentHash evidence)))
                ]
            )
        , ("transaction_date", readingValue dayText (readField dfTransactionDate evidence))
        ,
            ( "amount_minor"
            , readingValue moneyMinor (readField dfAmount evidence)
            )
        ,
            ( "counterparty_name"
            , readingValue id (readField dfCounterpartyName evidence)
            )
        ]
    where
        artifact = originalArtifact evidence
        statusCode = case evidenceStatus evidence of
            Evidence.Current -> "current"
            Evidence.Superseded _ _ -> "superseded"
            Evidence.Withdrawn _ -> "withdrawn"
        readingValue render = \case
            ConfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "confirmed")]
            UnconfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "unconfirmed")]
            NotRecorded -> ValueNull
