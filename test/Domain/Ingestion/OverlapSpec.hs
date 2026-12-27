-- | 並行して取り込んだ、同じ入出金の行（eyrie の設計書 8.4「同じ明細や証憑の取込」）。
module Domain.Ingestion.OverlapSpec (spec) where

import Data.List (permutations)
import Test.Hspec

import Domain.Book
import Domain.Book.Step
import Domain.Ingestion
import Domain.Shared.Actor (declaredUser)
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.StatementSteps
import Support.Stepping


spec :: Spec
spec = describe "FR-IMP-005 rows of one movement imported side by side" $ do
    created <- runIO bookCreated
    base <- runIO (expectRight "profiles and facts" (statementBase created))
    let
        on = decided
        load profile n text = on base [importingAs profile n created n [rowOf text "1,000" "-200"]]
        a = (2, [1], load "bank" 1 "支払")
        b = (3, [1], load "bank" 2 "支払")
        plainA = (2, [1], load "plain" 1 "支払")
        plainB = (3, [1], load "plain" 2 "支払")
        rowA = mkId 1100
        rowB = mkId 1200
        fact = mkId 50
        rowsIn records = do
            judged <- mapM (\order -> bookIngestion . judgedBook <$> foldlPut order) (permutations' records)
            pure [(outcome state rowA, outcome state rowB) | state <- judged]
        foldlPut = foldl' (\reached record -> reached >>= (`put` record)) (Right base)
        outcome state row =
            (\o -> (observationResolution o, observationDuplicateCandidate o)) <$> findObservation row state
        following records commands = do
            state <- foldl' (\reached record -> reached >>= (`put` record)) (Right base) records
            pure (on state (map WriteIngestion commands))
        unresolved = Just (Unresolved, Nothing)
        twinOf row = Just (Duplicate row FingerprintMatch, Just row)

    it "takes the row with the smaller identifier as the original when neither was handled" $
        rowsIn [a, b] `shouldBe` Right [(unresolved, twinOf rowA), (unresolved, twinOf rowA)]
    it "takes the handled row as the original, in every order" $ do
        let
            handled = following [b] [IdentifyObservation rowB fact (declaredUser "人") why]
        events <- expectRight "a handled row" handled
        reached <- expectRight "every order" (rowsIn [a, b, (4, [1, 3], events)])
        length reached `shouldBe` 3
        reached
            `shouldBe` replicate 3 (twinOf rowB, Just (Identified fact (declaredUser "人") why, Nothing))
    it "keeps both rows when both were handled, and reports the two transactions" $ do
        onA <- expectRight "a" (following [a] [IdentifyObservation rowA fact (declaredUser "人") why])
        onB <- expectRight "b" (following [b] [IdentifyObservation rowB (mkId 51) (declaredUser "人") why])
        state <- expectRight "both" (foldlPut [a, b, (4, [1, 2], onA), (5, [1, 3], onB)])
        findDoubleIdentifications (allObservations (bookIngestion (judgedBook state)))
            `shouldBe` [[rowA, rowB]]
    it "asks for a review instead when the rows have no balance" $
        rowsIn [plainA, plainB]
            `shouldBe` Right (replicate 2 (unresolved, Just (Unresolved, Just rowA)))
    it "does not tie rows of different movements" $
        rowsIn [a, (3, [1], load "bank" 2 "別の支払")] `shouldBe` Right (replicate 2 (unresolved, unresolved))
    it "keeps the original that the import itself recorded" $ do
        state <- expectRight "one import" (foldlPut [plainB])
        let
            third = (4, [1, 3], on state [importingAs "plain" 3 created 3 [rowOf "支払" "1,000" "-200"]])
        reached <- expectRight "every order" (traverse foldlPut (permutations' [plainA, plainB, third]))
        length reached `shouldBe` 3
        [outcome (bookIngestion (judgedBook r)) (mkId 1300) | r <- reached]
            `shouldBe` replicate 3 (Just (Unresolved, Just rowB))
    it "leaves a row that a person returned to unresolved" $ do
        events <- expectRight "reopened" (following [a, b] [UnresolveObservation rowB why])
        reached <- expectRight "every order" (rowsIn [a, b, (4, [1, 2, 3], events)])
        reached `shouldBe` replicate 2 (unresolved, unresolved)
    where
        -- 親より後に並ぶ順だけ
        permutations' records =
            [ order
            | order <- permutations records
            , and
                [ parent `elem` [n | (n, _, _) <- before']
                | (before', (_, known, _)) <- zip (scanl (\seen r -> seen <> [r]) [] order) order
                , parent <- known
                , parent /= 1
                ]
            ]
