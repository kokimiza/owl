module Domain.AgentActorSpec (spec) where

import Test.Hspec hiding (after)

import Domain.AgentActor
import Support.Fixtures


agid :: Int -> AgentId
agid = mkId


did :: Int -> AgentDraftId
did = mkId


moro :: AgentInput
moro =
    AgentInput {
        agentName = "モロ"
        , agentResponsible = mkId 900
        , agentScope = [DraftJournal, DraftFact]
        , agentValidTo = Just (day 2027 3 31)
        }


-- | 帳簿にいる利用者は一人だけ。
known :: AgentContext
known = recordingContext (== mkId 900)


stateFrom :: [AgentCommand] -> Either [AgentError] AgentState
stateFrom = go emptyAgents
    where
        go state [] = Right state
        go state (c : cs) = decide known c state >>= \events -> go (foldl' applyEvent state events) cs


after :: [AgentCommand] -> AgentCommand -> Either [AgentError] [AgentEvent]
after setup command = stateFrom setup >>= decide known command


spec :: Spec
spec = describe "Domain.AgentActor（6.31）" $ do
    it "AG1 エージェントを登録し、起票は下書きのまま確定しない" $ do
        let
            result =
                stateFrom
                    [ RegisterAgent (agid 1) moro
                    , DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "仕訳の下書き"
                    ]
        fmap (fmap draftStatus . findDraft (did 10)) result `shouldBe` Right (Just DraftPending)

    it "AG1 人間の承認で初めて承認済みになり、起票者と承認者が区別される" $ do
        let
            result =
                stateFrom
                    [ RegisterAgent (agid 1) moro
                    , DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "仕訳の下書き"
                    , ApproveAgentDraft (did 10) (mkId 900) (day 2026 12 21)
                    ]
        fmap (fmap draftParties . findDraft (did 10)) result
            `shouldBe` Right (Just (DraftParties (agid 1) (Just (mkId 900))))

    it "AG2 許可範囲外の起票は拒否する" $
        after
            [RegisterAgent (agid 1) moro]
            (DraftByAgent (did 10) (agid 1) ProposeDecision (day 2026 12 20) "判断の提案")
            `shouldRejectWith` AgentOutOfScope (agid 1) ProposeDecision

    it "AG2 失効後の起票は受け付けない" $
        after
            [RegisterAgent (agid 1) moro, RevokeAgent (agid 1) why]
            (DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "仕訳の下書き")
            `shouldRejectWith` AgentNotActive (agid 1)

    it "AG2 停止中の起票は受け付けない" $
        after
            [RegisterAgent (agid 1) moro, SuspendAgent (agid 1) why]
            (DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "仕訳の下書き")
            `shouldRejectWith` AgentNotActive (agid 1)

    it "AG2 有効期限を過ぎた起票は拒否する" $
        after
            [RegisterAgent (agid 1) moro]
            (DraftByAgent (did 10) (agid 1) DraftJournal (day 2027 4 1) "仕訳の下書き")
            `shouldRejectWith` AgentExpired (agid 1)

    it "未登録エージェントの起票は拒否する" $
        after
            []
            (DraftByAgent (did 10) (agid 99) DraftJournal (day 2026 12 20) "仕訳の下書き")
            `shouldRejectWith` AgentNotFound (agid 99)

    it "名前が空の登録は拒否する" $
        after [] (RegisterAgent (agid 1) moro {agentName = "  "})
            `shouldRejectWith` BlankAgentName

    it "許可範囲が空の登録は拒否する" $
        after [] (RegisterAgent (agid 1) moro {agentScope = []})
            `shouldRejectWith` EmptyAgentScope

    it "同じIDの二重登録は拒否する" $
        after [RegisterAgent (agid 1) moro] (RegisterAgent (agid 1) moro)
            `shouldRejectWith` AgentAlreadyRegistered (agid 1)

    it "概要が空の起票は拒否する" $
        after
            [RegisterAgent (agid 1) moro]
            (DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "")
            `shouldRejectWith` BlankDraftSummary

    it "承認済みの下書きを再度承認できない" $
        after
            [ RegisterAgent (agid 1) moro
            , DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "仕訳の下書き"
            , ApproveAgentDraft (did 10) (mkId 900) (day 2026 12 21)
            ]
            (ApproveAgentDraft (did 10) (mkId 900) (day 2026 12 22))
            `shouldRejectWith` DraftAlreadyDecided (did 10)

    it "却下した下書きは承認できない" $
        after
            [ RegisterAgent (agid 1) moro
            , DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "仕訳の下書き"
            , RejectAgentDraft (did 10) (mkId 900) why
            ]
            (ApproveAgentDraft (did 10) (mkId 900) (day 2026 12 22))
            `shouldRejectWith` DraftAlreadyDecided (did 10)

    it "失効済みを再度失効できない" $
        after [RegisterAgent (agid 1) moro, RevokeAgent (agid 1) why] (RevokeAgent (agid 1) why)
            `shouldRejectWith` AgentAlreadyRevoked (agid 1)

    it "AG1 帳簿にいない利用者は、運用者にも承認者にもなれない" $ do
        let
            drafted =
                [ RegisterAgent (agid 1) moro
                , DraftByAgent (did 10) (agid 1) DraftJournal (day 2026 12 20) "仕訳の下書き"
                ]
        after [] (RegisterAgent (agid 1) moro {agentResponsible = mkId 901})
            `shouldRejectWith` AgentHumanNotFound (mkId 901)
        after drafted (ApproveAgentDraft (did 10) (mkId 901) (day 2026 12 21))
            `shouldRejectWith` AgentHumanNotFound (mkId 901)
        after drafted (RejectAgentDraft (did 10) (mkId 901) why)
            `shouldRejectWith` AgentHumanNotFound (mkId 901)
