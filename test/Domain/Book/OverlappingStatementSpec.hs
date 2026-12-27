-- | 期間の重なる明細を並行して取り込み、別々に対応付けた帳簿の点検（設計書 6.4.4、7 章 CHK-OBS-03）。
module Domain.Book.OverlappingStatementSpec (spec) where

import Data.Text (Text)
import Data.Word (Word64)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Application.Command.Ingestion.IdentifyObservation (identifyObservation)
import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Command.Ingestion.MarkDuplicate (markDuplicate)
import Application.Command.Ingestion.UnresolveObservation (unresolveObservation)
import Application.Port.Fact.RecordFact (RecordFactResponse (..))
import Application.Port.Ingestion.DefineImportProfile
import Application.Port.Ingestion.IdentifyObservation
import Application.Port.Ingestion.ImportStatement
import Application.Port.Ingestion.MarkDuplicate
import Application.Port.Ingestion.UnresolveObservation
import Application.Port.Resolve.Input (EvidenceFileRequest (..))
import Application.Port.Resolve.Reference (displayFactIn, displayObservationIn)
import Domain.Book
import Domain.Book.Merge (Merged (..))
import Domain.Book.Merge.Fixture
import Domain.Ingestion
    ( ProfileInput (..)
    , RawRow (..)
    , Resolution (..)
    , allObservations
    , observationId
    , observationResolution
    )
import Domain.Shared.Check (CheckStatus (..), checkFindings, checkId, checkStatus)
import Support.AppFixtures
import Support.History (historyState)


listed :: BookState -> [(CheckStatus, Int)]
listed state =
    [ (checkStatus c, length (checkFindings c))
    | c <- checkBook emptyCheckInputs state
    , checkId c == "CHK-OBS-03"
    ]


-- | 一行の明細ファイルを取り込む。ファイルごとに中身のハッシュが違う。
importing :: Char -> Text -> ImportStatementRequest
importing name balance =
    request {isFile = (isFile request) {efHash = T.replicate 64 (T.singleton name)}}
    where
        request = statementRequest [RawRow ["機材の代金", "2027/02/28", balance, "-60,000"]]


-- | 片方の端末の記録：ファイルを取り込み、行を事実に対応付ける。事実を渡さなければ、新しく記録する。
device :: Word64 -> Char -> Text -> Maybe Text -> BookState -> IO [StoredTx]
device seed name balance known state = do
    recorded <- fork seed (recordOther "別の端末で記録した購入") state
    let
        (ready, fact) = case known of
            Just ref -> (state, ref)
            Nothing -> (committedState recorded, responseRecordedFact (committedResponse recorded))
    file <- fork (seed + 1) (\e s -> importStatement e s (importing name balance)) ready
    row <- firstOf (responseObservations (committedResponse file))
    identified <-
        fork
            (seed + 2)
            (\e s -> identifyObservation e s (IdentifyObservationRequest row fact "同じ支払"))
            (committedState file)
    pure ([stored recorded | known == Nothing] <> [stored file, stored identified])


-- | 二つの端末がそれぞれ取り込んで対応付けた帳簿を統合する。後の端末の残高を選べる。
merged :: ProfileInput -> Text -> IO BookState
merged profile balance = do
    (h, fact) <- base
    defined <-
        fork
            400
            (\e s -> defineImportProfile e s (DefineImportProfileRequest "bank" profile))
            (historyState h)
    a <- device 410 'c' "940,000" (Just fact) (committedState defined)
    b <- device 420 'd' balance Nothing (committedState defined)
    tip <- lastOne a
    either
        (fail . show)
        (pure . mergedState)
        (mergeAt (fst tip) (baseTxs h <> [stored defined] <> a <> b))
    where
        lastOne = firstOf . reverse


spec :: Spec
spec = describe "CHK-OBS-03 FR-IMP-005 同じ入出金を別々の取引に対応付けた明細" do
    it "lists a movement that two devices imported and matched to different transactions" do
        state <- merged bankProfile "940,000"
        listed state `shouldBe` [(Warning, 1)]
    it
        "is cleared by marking one of the rows as a duplicate, or by matching both to the same transaction"
        do
            state <- merged bankProfile "940,000"
            let
                rows = allObservations (bookIngestion state)
                facts = [fact | row <- rows, Identified fact _ _ <- [observationResolution row]]
            (original, twin) <- case map (displayObservationIn (bookIngestion state) . observationId) rows of
                [one, other] -> pure (one, other)
                others -> fail ("expected two rows, got " <> show others)
            freed <-
                fork 430 (\e s -> unresolveObservation e s (UnresolveObservationRequest twin "同じ入出金")) state
            marked <-
                fork
                    431
                    (\e s -> markDuplicate e s (MarkDuplicateRequest twin original "同じ入出金"))
                    (committedState freed)
            listed (committedState marked) `shouldBe` [(Passed, 0)]
            shared <- displayFactIn (bookFacts state) <$> firstOf facts
            rematched <-
                fork
                    432
                    (\e s -> identifyObservation e s (IdentifyObservationRequest twin shared "同じ支払"))
                    (committedState freed)
            listed (committedState rematched) `shouldBe` [(Passed, 0)]
    it "does not list rows whose balances differ" do
        different <- merged bankProfile "880,000"
        listed different `shouldBe` [(Passed, 0)]
    it "does not list rows without a balance, which may be separate movements" do
        state <- merged bankProfile {profileBalance = Nothing} "940,000"
        listed state `shouldBe` [(Passed, 0)]
    it "does not list a row that the user matched after being shown the duplicate" do
        (h, fact) <- base
        defined <-
            fork
                400
                (\e s -> defineImportProfile e s (DefineImportProfileRequest "bank" bankProfile))
                (historyState h)
        first <- fork 410 (\e s -> importStatement e s (importing 'c' "940,000")) (committedState defined)
        original <- firstOf (responseObservations (committedResponse first))
        matched <-
            fork
                411
                (\e s -> identifyObservation e s (IdentifyObservationRequest original fact "支払"))
                (committedState first)
        other <- fork 412 (recordOther "別の購入") (committedState matched)
        second <- fork 413 (\e s -> importStatement e s (importing 'd' "940,000")) (committedState other)
        twin <- firstOf (responseObservations (committedResponse second))
        freed <-
            fork
                414
                (\e s -> unresolveObservation e s (UnresolveObservationRequest twin "別の支払"))
                (committedState second)
        done <-
            fork
                415
                ( \e s ->
                    identifyObservation
                        e
                        s
                        (IdentifyObservationRequest twin (responseRecordedFact (committedResponse other)) "別の支払")
                )
                (committedState freed)
        listed (committedState done) `shouldBe` [(Passed, 0)]
    it "does not apply to a book without statements" do
        s <- bookCreated
        listed s `shouldBe` [(NotApplicable, 0)]
