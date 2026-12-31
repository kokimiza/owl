-- | 法定保存・法令の規則・保存先の照会（設計書 11.2）。
module Interface.Controller.Book.Listing.Preservation
    ( preservationStatus
    , retentionList
    , legalRules
    , storageDetail
    , evidenceLocations
    )
where

import Data.Text (Text)
import Data.Time.LocalTime (zonedTimeToUTC)
import Data.Traversable (for)

import Steady.Utf8 qualified as Utf8

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Context (findUsableLocations)
import Domain.LegalRule (LegalRule (..), adoptedRuleSets, ruleIdText, ruleSetRules)
import Domain.Shared.DateRange (containsDay)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Listing
import Interface.Controller.Book.Listing.Common
import Interface.Presenter.Book.Listing
import Query.PreservationView

import Domain.Preservation qualified as P
import Domain.Storage qualified as S


-- | 電子取引データの保存の評価。証憑・会計期間で絞る。
preservationStatus :: Inquiry -> Maybe Text -> Maybe Text -> Either [Text] [Text]
preservationStatus inquiry wanted name = do
    range <- traverse (periodNamed inquiry) name
    chosen <- traverse (named inquiry . resolveEvidence (bookEvidence state)) wanted
    Right case chosen of
        Just i ->
            concatMap
                (presentPreservationDetail lang state)
                [r | r <- preservationRows now state, rowEvidence r == i]
        Nothing ->
            presentPreservation
                lang
                state
                [r | r <- electronicRows now state, maybe True (`containsDay` rowTransactionDay r) range]
    where
        now = zonedTimeToUTC (inquiryNow inquiry)
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 保存期間。
retentionList :: Inquiry -> Maybe Text -> Either [Text] [Text]
retentionList inquiry wanted = do
    chosen <- traverse (named inquiry . resolveEvidence (bookEvidence state)) wanted
    Right . presentRetention lang state $
        [ r
        | r <- retentionRows (inquiryDay inquiry) state
        , maybe True (== P.obligationEvidence (retentionOf r)) chosen
        ]
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 採用した法令の規則。
legalRules :: Inquiry -> Maybe Text -> Either [Text] [Text]
legalRules inquiry wanted =
    let
        rules = concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state))
    in
        Right case wanted of
            Nothing -> presentRules lang rules
            Just name -> case [r | r <- rules, ruleIdText (ruleId r) == name] of
                [] -> [listingText lang NoRules]
                found -> concatMap (presentRule lang) found
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 一つの保存先と、保管している原本の件数。
storageDetail :: Inquiry -> Text -> Either [Text] [Text]
storageDetail inquiry wanted = do
    i <- named inquiry (resolveStorage (bookStorage state) wanted)
    Right $
        foldMap
            ( \provider ->
                presentStorage
                    lang
                    (displayStorageIn (bookStorage state) i)
                    provider
                    (length (S.findActiveLocationsIn i (bookStorage state)))
            )
            (S.findStorage i (bookStorage state))
    where
        lang = inquiryLanguage inquiry
        state = inquiryState inquiry


-- | 原本の所在。所在の文字列は、この帳簿の鍵で開けたものだけを示す。
evidenceLocations :: Inquiry -> Text -> IO (Either [Text] [Text])
evidenceLocations inquiry wanted = for (named inquiry (resolveEvidence (bookEvidence state) wanted)) \i -> do
    rows <-
        traverse
            ( \l -> (l,) . fmap Utf8.decodeUtf8Lenient <$> openLocator book (S.locationLocator (S.locationInput l))
            )
            (findUsableLocations i state)
    pure (presentLocations lang state i rows)
    where
        lang = inquiryLanguage inquiry
        book = inquiryBook inquiry
        state = inquiryState inquiry
