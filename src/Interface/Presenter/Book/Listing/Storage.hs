-- | 原本の所在と保存先
module Interface.Presenter.Book.Listing.Storage
    ( presentLocations
    , presentStorage
    )
where

import Data.Foldable (toList)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book
import Domain.Evidence (EvidenceId)
import Domain.Shared.IdResolution (displayIdAmong)
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Cli.Originals
    ( availabilityText
    , erasureProgressText
    , operationText
    , providerText
    )
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Listing.Common
import Query.OriginalPlacesView (originalErasureProgress)

import Domain.Storage qualified as S


-- 保存先 ---------------------------------------------------------------------

-- | 原本の所在。所在の文字列は、この端末の鍵で開けたときだけ示す。
presentLocations
    :: Language -> BookState -> EvidenceId -> [(S.StorageLocation, Maybe Text)] -> [Text]
presentLocations lang state evidence rows
    | Just progress <- originalErasureProgress evidence state = [erasureProgressText lang progress]
    | otherwise =
        table
            lang
            [StorageColumn, LocatorColumn, CustodianColumn, AvailabilityColumn, ObservedColumn, VerifiedColumn]
            [ [ displayIdAmong stores (S.locationStorage input)
              , orNone lang id locator
              , S.locationCustodian input
              , orNone lang (availabilityText lang . S.observedAvailability) (S.currentObservation l)
              , orNone lang (T.show . S.observedAt) (S.currentObservation l)
              , orNone lang T.show (S.lastVerifiedAt l)
              ]
            | (l, locator) <- rows
            , let
                input = S.locationInput l
            ]
            <> [say lang ObservationNote | not (null rows)]
    where
        stores = map S.storageId (S.findAllStorage (bookStorage state))


presentStorage :: Language -> Text -> S.StorageProvider -> Int -> [Text]
presentStorage lang shown provider held =
    pairs
        lang
        [ (IdColumn, shown)
        , (KindColumn, providerText lang (S.providerType input))
        , (CapabilityColumn, joinedText (map (operationText lang) (toList (S.capabilities input))))
        , (LocatorColumn, say lang (RowCount held))
        ]
    where
        input = S.storageInput provider
