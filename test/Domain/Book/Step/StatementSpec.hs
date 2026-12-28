-- | 届いた明細の取込と行の扱い（eyrie の設計書 8.4「同じ明細や証憑の取込」）。
module Domain.Book.Step.StatementSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Domain.Book
import Domain.Book.Step
import Domain.Book.Step.Cell (Cell (..))
import Domain.Event
import Domain.Ingestion
import Domain.Shared.Actor (declaredUser)
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.StatementSteps
import Support.Stepping

import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion.Batch qualified as Batch
import Domain.Ingestion.Observation qualified as Row


spec :: Spec
spec = describe "step for statements" $ do
    created <- runIO bookCreated
    base <- runIO (expectRight "profiles and facts" (statementBase created))
    let
        on = decided
        write = map WriteIngestion
        rows = [rowOf "支払" "1,000" "-200", rowOf "入金" "1,300" "300", RawRow ["壊れた行"]]
        load n = importing created n
        imported = on base [load 1 rows]
    loaded <- runIO (expectRight "an import" (put base (2, [1], imported)))
    let
        beside x y = outcomeIn [1, 2] loaded (on loaded x) (on loaded y)
        first' = mkId 1100
        second' = mkId 1101
        person = declaredUser "owner"
        identify row n = IdentifyObservation row (mkId n) person why
        forged event = put loaded (3, [1, 2], [IngestionEvent event])
        retract n = WriteFact (Fact.RetractFact (Fact.KnowledgeInput (day 2027 2 11) Nothing) (mkId n) why)
        ignoring row = write [IgnoreObservation row why]

    describe "profiles" $ do
        let
            define columns = write [DefineImportProfile "bank" (profileOf columns)]
        it "takes the same new version once, and asks when the readings differ" $ do
            beside (define Nothing) (define Nothing) `shouldBe` Right Together
            beside (define Nothing) (define (Just (Named "残"))) `shouldBe` Right Chosen
            beside (define Nothing) (write [DefineImportProfile "card" (profileOf Nothing)])
                `shouldBe` Right Together
        it "refuses a version out of turn" $
            forged (ImportProfileDefined (ProfileRef "bank" 3) (profileOf Nothing))
                `shouldSatisfy` refusedOtherwise

    describe "imports" $ do
        it "takes separate files together, even when their rows overlap" $
            beside [load 2 (take 2 rows)] [load 3 (drop 1 rows)] `shouldBe` Right Together
        it "takes overlapping files together when neither writer knew the other" $
            outcomeIn [1] base (on base [load 1 rows]) (on base [load 2 rows]) `shouldBe` Right Together
        it "takes the same import once, and asks when one file is imported twice" $ do
            outcomeIn [1] base imported imported `shouldBe` Right Together
            let
                other = on base [importingAs "bank" 1 created 5 rows]
            outcomeIn [1] base imported other `shouldBe` Right Chosen
        it "takes an import whose file was withdrawn beside it" $ do
            let
                known = on loaded [WriteEvidence (Evidence.WithdrawEvidence (mkId 751) why)]
                again = on loaded [importingAs "plain" 1 created 4 (take 1 rows)]
            outcomeIn [1, 2] loaded known again `shouldBe` Right Together
        it "records only the headers the profile reads by name, and blanks the others" $ do
            let
                headed (WriteIngestion (ImportStatement i e input ref account declared headers cells)) =
                    WriteIngestion
                        (ImportStatement i e input ref account declared (headers <> ["名義 山田"]) (map widen cells))
                headed other = other
                widen = \case
                    (i, RawRow cells) -> (i, RawRow (cells <> ["x"]))
                    row -> row
            [batchHeaders batch | IngestionEvent (StatementImported batch _) <- on base [headed (load 1 rows)]]
                `shouldBe` [["摘要", "日付", "残高", "金額", ""]]
        it "refuses an import that does not match its rows" $ case imported of
            [_, IngestionEvent (StatementImported batch read')] -> do
                let
                    withRows f = put (assuredRight registered) (3, [1, 2], [IngestionEvent (StatementImported batch (f read'))])
                    registered = put base (2, [1], take 1 imported)
                    withBatch b = put (assuredRight registered) (3, [1, 2], [IngestionEvent (StatementImported b read')])
                withRows id `shouldSatisfy` taken
                withRows (map \r -> r {Row.rejectedFacts = mempty, Row.resolution = Ignored why})
                    `shouldSatisfy` refusedOtherwise
                withRows (map \r -> r {Row.duplicateCandidate = Just first'}) `shouldSatisfy` refusedOtherwise
                withRows (map \r -> r {Row.rawCells = take 1 (Row.rawCells r)}) `shouldSatisfy` notAllowed
                withRows (take 1) `shouldSatisfy` notAllowed
                -- 一つの取込の中の行は、指紋がどれも違う
                withRows (\rs -> [r {Row.rowFingerprint = p} | r <- rs, p <- take 1 (map Row.rowFingerprint rs)])
                    `shouldSatisfy` notAllowed
                withRows (map \r -> r {Row.sourceRow = Row.sourceRow r + 5}) `shouldSatisfy` notAllowed
                withBatch (setHeaders ["日付"] batch) `shouldSatisfy` (not . taken)
                -- 読み方が指さない見出しは記録に残らないので、書き足した記録は断る
                withBatch (setHeaders (batchHeaders batch <> ["名義 山田"]) batch) `shouldSatisfy` refusedOtherwise
                withBatch (setErrors (\e -> e {rowErrorCells = ["支払", "2027/02/10", "1", "1"]}) batch)
                    `shouldSatisfy` notAllowed
                withBatch (setEvidence (mkId 799) batch) `shouldSatisfy` notAllowed
            _ -> expectationFailure "expected the evidence and the import"
        it "FR-EYR-030 judges an import by what was read, without its wording" $ do
            veiled <- expectRight "an import without its wording" (withWording "…" imported)
            put base (2, [1], veiled) `shouldSatisfy` taken
        it "refuses a reading that the profile cannot give" $ case imported of
            [registered, IngestionEvent (StatementImported batch read')] -> do
                let
                    reading f =
                        put
                            base
                            ( 2
                            , [1]
                            ,
                                [ registered
                                , IngestionEvent
                                    (StatementImported batch (map (\r -> r {Row.normalizedRow = f (Row.normalizedRow r)}) read'))
                                ]
                            )
                reading id `shouldSatisfy` taken
                -- 残高の欄が空の行もあるので、残高がないことは断らない
                reading (\row -> row {rowBalance = Nothing}) `shouldSatisfy` taken
                reading (\row -> row {rowCounterparty = Just "相手"}) `shouldSatisfy` notAllowed
                reading (\row -> row {rowReference = Just "番号"}) `shouldSatisfy` notAllowed
                -- 期間は、読み取った日付から求める
                reading (\row -> row {rowDate = day 2027 3 1}) `shouldSatisfy` refusedOtherwise
            _ -> expectationFailure "expected the evidence and the import"
        it
            "FR-IMP-005 does not take rows of different amounts for one movement, whatever their fingerprints"
            $ case on base [load 2 [rowOf "支払" "1,000" "-900"]] of
                [registered, IngestionEvent (StatementImported batch read')] -> do
                    let
                        borrowed =
                            [ row {Row.rowFingerprint = Row.observationFingerprint known}
                            | row <- read'
                            , Just known <- [findObservation first' (bookIngestion (judgedBook loaded))]
                            ]
                        record parents' = (3, parents', [registered, IngestionEvent (StatementImported batch borrowed)])
                    length borrowed `shouldBe` 1
                    for_ [[1], [1, 2]] \parents' -> do
                        reached <- expectRight "taken" (put loaded (record parents'))
                        map observationResolution (allObservations (bookIngestion (judgedBook reached)))
                            `shouldBe` replicate 3 Unresolved
                _ -> expectationFailure "expected the evidence and the import"
        it "asks when a registered file is imported twice in the same way" $ do
            let
                again n = [importingAs "plain" 1 created n (take 1 rows)]
            beside (again 4) (again 5) `shouldBe` Right Chosen
        it "refuses an import that takes the id, the evidence or a row id of another" $
            case on loaded [load 2 [rowOf "別" "9" "9"]] of
                [registered, IngestionEvent (StatementImported batch read')] -> do
                    let
                        withBatch b r = put loaded (3, [1, 2], [registered, IngestionEvent (StatementImported b r)])
                    withBatch batch read' `shouldSatisfy` taken
                    withBatch (setImport (mkId 701) batch) read' `shouldSatisfy` notAllowed
                    withBatch (setEvidence (mkId 751) batch) read' `shouldSatisfy` notAllowed
                    withBatch batch (map (\r -> r {Row.observedId = first'}) read') `shouldSatisfy` notAllowed
                _ -> expectationFailure "expected the evidence and the import"
        it "refuses an import that hides a known duplicate" $ do
            let
                unaware = on base [load 2 rows]
            put loaded (3, [1], unaware) `shouldSatisfy` taken
            put loaded (3, [1, 2], unaware) `shouldSatisfy` refusedOtherwise

    describe "rows" $ do
        it "asks when one row is handled in two ways" $ do
            beside (write [identify first' 50]) (write [identify first' 51]) `shouldBe` Right Chosen
            beside (write [identify first' 50]) (ignoring first') `shouldBe` Right Chosen
            beside (write [identify first' 50]) (write [identify first' 50]) `shouldBe` Right Together
            beside (write [identify first' 50]) (ignoring second') `shouldBe` Right Together
        it "names the row" $ do
            reached <- expectRight "identified" (put loaded (3, [1, 2], on loaded (write [identify first' 50])))
            put reached (4, [1, 2], on loaded (ignoring first'))
                `shouldBe` Left (OverwritesUnknown (ObservationCell first'))
        it "takes the same mark of a duplicate once" $
            beside (write [MarkDuplicate first' second' why]) (write [MarkDuplicate first' second' why])
                `shouldBe` Right Together
        it "asks when two rows are each marked as a duplicate of the other" $
            beside (write [MarkDuplicate first' second' why]) (write [MarkDuplicate second' first' why])
                `shouldBe` Right Chosen
        it "keeps a match beside a retraction of its fact, but not to a fact that was never confirmed" $ do
            beside (write [identify first' 50]) [retract 50] `shouldBe` Right Together
            forged (ObservationIdentified first' (mkId 59) person why) `shouldSatisfy` notAllowed
        it "takes different rejections together, and asks when their reasons differ" $ do
            let
                reject n r = write [RejectCandidate first' (mkId n) r]
            beside (reject 50 why) (reject 51 why) `shouldBe` Right Together
            beside (reject 50 why) (reject 50 why) `shouldBe` Right Together
            beside (reject 50 why) (reject 50 (reason "別")) `shouldBe` Right Chosen
        it "asks when a row is reopened beside another handling" $ do
            let
                known = on loaded (write [identify first' 50])
            reached <- expectRight "identified" (put loaded (3, [1, 2], known))
            let
                reopen r = on reached (write [UnresolveObservation first' r])
            outcomeIn [1, 2, 3] reached (reopen why) (reopen why) `shouldBe` Right Together
            outcomeIn [1, 2, 3] reached (reopen why) (reopen (reason "別")) `shouldBe` Right Chosen
        it "refuses to reopen a row twice in turn" $ do
            forgedOnce <- expectRight "reopened" (forged (ObservationUnresolved first' why))
            put forgedOnce (4, [1, 2, 3], [IngestionEvent (ObservationUnresolved first' why)])
                `shouldSatisfy` notAllowed
    where
        assuredRight = either (error . show) id
        setHeaders h (Batch.ImportBatch a b c d e f g r _) = Batch.ImportBatch a b c d e f g r h
        setImport i (Batch.ImportBatch _ b c d e f g r h) = Batch.ImportBatch i b c d e f g r h
        setEvidence i (Batch.ImportBatch a _ c d e f g r h) = Batch.ImportBatch a i c d e f g r h
        setErrors f' (Batch.ImportBatch a b c d e f g (Batch.ImportResult t n u v w errors) h) =
            Batch.ImportBatch
                a
                b
                c
                d
                e
                f
                g
                ( Batch.ImportResult
                    t
                    n
                    u
                    v
                    w
                    (map (f' . (\x -> x {rowErrorIssues = [MissingColumn (Named "日付")]})) errors)
                )
                h
