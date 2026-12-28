-- | 電子取引データの検索（FR-ETX-003）。
module Query.EvidenceSearchSpec (spec) where

import Control.Monad (foldM)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec
import Test.QuickCheck

import Data.Text qualified as T

import Application.Command.Env (Committed (..), freshId)
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Resolve.Input (EvidenceFileRequest (..))
import Domain.Book (BookState, applyEvent, bookEvidence)
import Domain.Event (DomainEvent (..))
import Domain.Shared.Money (Currency (JPY), Money (..))
import Query.EvidenceSearch
import Support.AppFixtures

import Domain.Evidence qualified as E


type Confirmed = (Maybe Day, Maybe Integer, Maybe Text)


spec :: Spec
spec = beforeAll registeredEvidence $ describe "FR-ETX-003 AC-078 電子取引データの検索" do
    it "finds exactly what satisfies every condition, in the order of the evidence" \(state, found) ->
        checkCoverage $
            forAll (vectorOf (length found) confirmedFields) \rows ->
                forAll conditions \criteria ->
                    let
                        expected = [e | (e, row) <- zip found rows, satisfies criteria row]
                    in
                        cover 20 (not (null expected)) "some found"
                            $ cover 20 (length expected < length rows) "some left out"
                            $ searchEvidence criteria (foldl' confirm state (zip found rows)) === expected
    it "does not take a field that was only extracted as confirmed" \(state, found) -> do
        let
            fields = documentFields (Just (day 3), Just 100, Just "Example")
            extracted = foldl' applyEvent state [EvidenceEvent (E.DocumentFieldsExtracted e fields) | e <- found]
        length found `shouldBe` 16
        searchEvidence everything extracted `shouldBe` found
        searchEvidence everything {party = Just "example"} extracted `shouldBe` []
    it "FR-ETX-004 finds evidence by all three items exactly when none of them is left unconfirmed" \(state, found) ->
        checkCoverage $
            forAll (elements found) \e ->
                forAll confirmedFields \row@(date, price, name) ->
                    let
                        confirmed = confirm state (e, row)
                        missing = E.unsearchableItems <$> E.findEvidence e (bookEvidence confirmed)
                        found' = case (date, price, name) of
                            (Just d, Just p, Just n)
                                | not (T.null n) ->
                                    e `elem` searchEvidence (Search (Just d) (Just d) (Just p) (Just p) (Just n)) confirmed
                            _ -> False
                    in
                        cover 20 found' "found"
                            $ cover 20 (not found') "not found"
                            $ (missing == Just []) === found'
    it "FR-SCN-001 looks through scanned documents as well" \(state, found) -> do
        scanned <-
            expectCommitted
                ( registerEvidence
                    (envOn 41)
                    state
                    (evidenceRequest '0') {efHash = T.replicate 32 "0b", efMethod = E.ScannedPaper}
                )
        searchEvidence everything (committedState scanned) `shouldMatchList` freshId 1 (envOn 41) : found
    it "leaves out evidence that the law does not ask to search" \(state, found) -> do
        paper <-
            expectCommitted
                ( registerEvidence
                    (envOn 40)
                    state
                    (evidenceRequest '0') {efHash = T.replicate 32 "0a", efMethod = E.PaperOriginal}
                )
        searchEvidence everything (committedState paper) `shouldBe` found
    where
        everything = Search Nothing Nothing Nothing Nothing Nothing


-- | 条件の定義。条件ごとに、確認した値があって、範囲（両端を含む）か部分一致に収まること。
satisfies :: Search -> Confirmed -> Bool
satisfies criteria (date, price, name) =
    and
        [ maybe True (\from -> maybe False (from <=) date) (fromDay criteria)
        , maybe True (\to -> maybe False (to >=) date) (toDay criteria)
        , maybe True (\low -> maybe False (low <=) price) (minimumAmount criteria)
        , maybe True (\high -> maybe False (high >=) price) (maximumAmount criteria)
        , maybe
            True
            (\needle -> maybe False (T.isInfixOf (T.toCaseFold needle) . T.toCaseFold) name)
            (party criteria)
        ]


registeredEvidence :: IO (BookState, [E.EvidenceId])
registeredEvidence = do
    s <- bookCreated
    (state, found) <- foldM register (s, []) (zip [4 ..] (['0' .. '9'] <> ['a' .. 'f']))
    pure (state, reverse found)
    where
        register (s, found) (n, c) = do
            saved <- expectCommitted (registerEvidence (envOn n) s (evidenceRequest c))
            pure (committedState saved, freshId 1 (envOn n) : found)


confirm :: BookState -> (E.EvidenceId, Confirmed) -> BookState
confirm state (e, row) = applyEvent state (EvidenceEvent (E.DocumentFieldsConfirmed e (documentFields row)))


documentFields :: Confirmed -> E.DocumentFields
documentFields (date, price, name) =
    E.noDocumentFields {
        E.dfTransactionDate = date
        , E.dfAmount = Money JPY <$> price
        , E.dfCounterpartyName = name
        }


confirmedFields :: Gen Confirmed
confirmedFields =
    (,,)
        <$> optional dates
        <*> optional amounts
        <*> optional (elements ["株式会社ヤマダ商店", "Example, Inc.", "straße GmbH", "ヤマダ工業", ""])


conditions :: Gen Search
conditions =
    Search
        <$> rarely dates
        <*> rarely dates
        <*> rarely amounts
        <*> rarely amounts
        <*> rarely (elements ["ヤマダ", "EXAMPLE", "STRASSE", "無い名前", ""])
    where
        rarely gen = frequency [(3, pure Nothing), (1, Just <$> gen)]


optional :: Gen a -> Gen (Maybe a)
optional gen = frequency [(1, pure Nothing), (4, Just <$> gen)]


dates :: Gen Day
dates = day <$> chooseInt (1, 6)


-- | 境界に当たるよう狭く選び、'Data.Int.Int64' を超える額と負の額も混ぜる。
amounts :: Gen Integer
amounts = elements ([-2 .. 2] <> [10 ^ (24 :: Int), 10 ^ (24 :: Int) + 1, -(10 ^ (24 :: Int))])


day :: Int -> Day
day = fromGregorian 2027 3
