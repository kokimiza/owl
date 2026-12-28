-- | 届いた AI エージェントの記録（eyrie の設計書 8.4）。
module Domain.Book.Step.AgentSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Test.Hspec

import Domain.Actor.Registry (ActorEvent (ActorRegistered), ActorRole (..))
import Domain.AgentActor
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.Shared.Reason (Reason, mkReason)
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping


spec :: Spec
spec = describe "step for agents" $ do
    created <- runIO bookCreated
    let
        alice = mkId 80
        bob = mkId 81
        agent = mkId 1
        withPeople =
            unjudged
                [ActorEvent (ActorRegistered alice "Alice" Owner), ActorEvent (ActorRegistered bob "Bob" Owner)]
                nothingJudged {judgedBook = created}
        write = WriteAgent
        register = write (RegisterAgent agent (AgentInput "モロ" alice [DraftJournal] (Just (day 2027 3 31))))
        draft n = write (DraftByAgent (mkId n) agent DraftJournal (day 2027 3 1) "仕訳の下書き")
        suspend because = write (SuspendAgent agent because)
        revoke because = write (RevokeAgent agent because)
        approve human d = write (ApproveAgentDraft (mkId 10) human (day 2027 3 d))
        reject human because = write (RejectAgentDraft (mkId 10) human because)
        other = reasonFor "範囲の見直し"
        base = put withPeople (1, [], decided withPeople [register, draft 10])
        beside x y = base >>= \b -> outcomeIn [1] b (decided b x) (decided b y)
        kindIn judged = agentActorStateKind <$> findAgent agent (bookAgents (judgedBook judged))
        both x y = do
            b <- base
            afterX <- put b (101, [1], decided b x)
            put afterX (102, [1], decided b y)

    it "停止・失効と、並行した新しい下書きは統合し、下書きを残す" $
        for_ [suspend why, revoke why] \stop -> do
            beside [stop] [draft 11] `shouldBe` Right Together
            fmap (length . findAllDrafts . bookAgents . judgedBook) (both [stop] [draft 11]) `shouldBe` Right 2

    it "AG1 AG3 記録の主体でない利用者が決めたと書いた、承認・却下を断る" $
        for_ [approve bob 2, reject bob why] \by -> do
            b <- either (fail . show) pure base
            let
                record = (101, [1], decided b [by])
            fmap (const ()) (putAs (RegisteredAs alice) b record) `shouldBe` Left (DecidedByAnother bob)
            fmap (const ()) (putAs (SaidToBe "bob") b record) `shouldBe` Left (DecidedByAnother bob)
            fmap (const ()) (putAs (RegisteredAs bob) b record) `shouldBe` Right ()

    it "停止・失効と、並行した承認・却下は統合する" $
        for_ [suspend why, revoke why] \stop -> do
            beside [stop] [approve alice 2] `shouldBe` Right Together
            beside [stop] [reject alice why] `shouldBe` Right Together

    it "停止と失効は統合し、失効が残る" $ do
        beside [suspend why] [revoke why] `shouldBe` Right Together
        fmap kindIn (both [revoke why] [suspend why]) `shouldBe` Right (Just AgentRevoked)
        fmap kindIn (both [suspend why] [revoke why]) `shouldBe` Right (Just AgentRevoked)

    it "理由の違う停止どうし・失効どうしも統合する" $ do
        beside [suspend why] [suspend other] `shouldBe` Right Together
        beside [revoke why] [revoke other] `shouldBe` Right Together

    it "同じ承認・却下は一つにまとめる" $ do
        beside [approve alice 2] [approve alice 2] `shouldBe` Right Together
        beside [reject alice why] [reject alice why] `shouldBe` Right Together

    it "承認と却下、違う人・違う日の承認、理由か人の違う却下は、人が選ぶ" $
        for_
            [ (approve alice 2, reject alice why)
            , (approve alice 2, approve bob 2)
            , (approve alice 2, approve alice 3)
            , (reject alice why, reject alice other)
            , (reject alice why, reject bob why)
            ]
            \(x, y) -> beside [x] [y] `shouldBe` Right Chosen

    it "停止・失効を知っていた人の、そのエージェントの下書きは断る" $
        for_ [suspend why, revoke why] \stop -> do
            let
                known = do
                    b <- base
                    stopped <- put b (2, [1], decided b [stop])
                    put stopped (3, [1, 2], decided b [draft 11])
            known `shouldSatisfy` notAllowed

    it "二つの停止の片方だけを知っていた人の下書きも断る" $ do
        let
            known = do
                b <- base
                stopped <- both [suspend why] [suspend other]
                put stopped (3, [1, 102], decided b [draft 11])
        known `shouldSatisfy` notAllowed

    it "失効を知っていた人の、停止と失効は断る" $
        for_ [suspend other, revoke other] \again -> do
            let
                known = do
                    b <- base
                    revoked <- put b (2, [1], decided b [revoke why])
                    put revoked (3, [1, 2], decided b [again])
            known `shouldSatisfy` notAllowed

    it "停止・失効・下書きの一部だけを知る記録が混ざっても、届いた順に依らない" $ do
        let
            results = do
                b <- base
                let
                    orders =
                        arrivals
                            [ (2, [1], decided b [suspend why])
                            , (3, [1], decided b [revoke why])
                            , (4, [1], decided b [draft 11])
                            , (5, [1, 2], decided b [suspend other])
                            , (6, [1, 4], decided b [approve alice 2])
                            ]
                pure (length orders, ordersOf b orders)
        case results of
            Left refusal -> expectationFailure (show refusal)
            Right (count, judged) -> do
                count `shouldBe` 30
                judged `shouldSatisfy` all taken
                judged `shouldSatisfy` (\results' -> and (zipWith (==) results' (drop 1 results')))

    it "判断を通らない記録は断る" $
        for_
            [ AgentRegistered (mkId 2) (AgentInput "モロ" (mkId 82) [DraftJournal] Nothing)
            , AgentDrafted (mkId 12) agent DraftFact (day 2027 3 1) "許可範囲の外"
            , AgentDrafted (mkId 12) agent DraftJournal (day 2027 4 1) "期限の後"
            , AgentDraftApproved (mkId 10) (mkId 82) (day 2027 3 2)
            , AgentDraftApproved (mkId 13) alice (day 2027 3 2)
            ]
            \event -> (base >>= \b -> put b (2, [1], [AgentEvent event])) `shouldSatisfy` notAllowed
    where
        reasonFor :: Text -> Reason
        reasonFor = either (error . show) id . mkReason
