-- | 取り込んだ明細と、帳簿の事実の照合候補（設計書 6.5、FR-MAT-002）。
module Domain.Book.ObservationMatchSpec (spec) where

import Test.Hspec

import Application.Command.Env (Committed (..))
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Ingestion.ImportStatement (importStatement)
import Application.Port.Fact.RetractFact (RetractFactRequest (..))
import Application.Port.Resolve.Reference (displayFactIn)
import Domain.Book (BookState, bookFacts, bookIngestion)
import Domain.Book.ObservationMatch
import Domain.Fact (InitialFactStatus (..))
import Domain.Ingestion
    ( MatchCandidate (..)
    , RawRow (..)
    , allObservations
    , findUnresolvedObservations
    , observationId
    , observationNormalized
    , rowDate
    )
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures
import Support.Fixtures (day)


-- | 事実と同じ日・同じ額の明細を取り込んだ帳簿の、候補の事実。
candidatesOf :: BookState -> IO [EntityRef]
candidatesOf state = do
    c <-
        expectCommitted
            ( importStatement
                (envOn 8)
                state
                (statementRequest [RawRow ["機材の購入", "2027/02/10", "1,000,000", "-100000"]])
            )
    let
        withRow = committedState c
    pure
        [ ref
        | o <- allObservations (bookIngestion withRow)
        , MatchCandidate ref _ <- findMatchCandidates withRow (observationId o)
        ]


spec :: Spec
spec = do
    describe "findMatchCandidates" $
        it "FR-MAT-002 suggests a fact, a draft too, but not one that was retracted" $ do
            s <- profiled
            (withDraft, draft) <- recordedFact 5 AsDraft s
            (withBoth, confirmed) <- recordedFact 6 AsConfirmed withDraft
            candidatesOf withBoth >>= (`shouldMatchList` [RefFact draft, RefFact confirmed])
            retracted <-
                expectCommitted
                    ( retractFact
                        (envOn 7)
                        withBoth
                        (RetractFactRequest Nothing (displayFactIn (bookFacts withBoth) confirmed) "記録の誤り")
                    )
            candidatesOf (committedState retracted) >>= (`shouldBe` [RefFact draft])
    describe "findUnresolvedObservations" $
        it "FR-IMP-003 lists the rows still to be identified, the earliest first" $ do
            s <- profiled
            c <-
                expectCommitted
                    ( importStatement
                        (envOn 8)
                        s
                        ( statementRequest
                            [ RawRow ["後", "2027/03/05", "1,000,000", "-300"]
                            , RawRow ["先", "2027/02/10", "1,000,000", "-200"]
                            ]
                        )
                    )
            map
                (rowDate . observationNormalized)
                (findUnresolvedObservations (bookIngestion (committedState c)))
                `shouldBe` [day 2027 2 10, day 2027 3 5]
