-- | 宣言した抹消の、まだ消していない実体の表示（設計書 9.15.4、FR-RET-004）。
module Interface.Presenter.History.PendingRedactionSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (bookMembership)
import Domain.Membership (findAllMembers, memberPeer)
import Domain.Shared.IdResolution (displayIdAmong)
import Infrastructure.OpenBook (ErasureHold (..), PendingRedaction (..))
import Interface.Catalog.Language (Language (..))
import Interface.Cli.History (RedactionAction (..), redactionCommand)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.History.PendingRedaction (holdLines)
import Interface.Presenter.History.RedactValues (presentErased, presentPending)
import Interface.Presenter.Notice (Notice (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures (lastOf, mkId)


spec :: Spec
spec = describe "9.15.4 FR-RET-004 削除を待っている抹消の表示" $ do
    it "names the devices to wait for by the ID that owl peer revoke accepts, in both languages" $ do
        s <- bookCreated
        let
            peers = map memberPeer (findAllMembers (bookMembership s))
        peer <- lastOf "a member" peers
        for_ [English, Japanese] \lang -> do
            let
                shown = T.unlines (holdLines lang s [AwaitsDevices (peer :| [])])
            shown `shouldSatisfy` T.isInfixOf (displayIdAmong peers peer)
            shown `shouldSatisfy` T.isInfixOf "owl peer revoke"
    it "does not report the deletion as done while it waits" $ do
        s <- bookCreated
        let
            shownAs holds = noticeLines (outcomeNotice (presentErased Japanese s 1 holds))
        shownAs [] `shouldNotBe` shownAs [BranchesRemain]
        T.unlines (shownAs [BranchesRemain]) `shouldSatisfy` T.isInfixOf "まだ消していません"
        T.unlines (shownAs [BranchesRemain]) `shouldSatisfy` T.isInfixOf "分岐"
        T.unlines (shownAs []) `shouldSatisfy` (not . T.isInfixOf "まだ消していません")
    it "lists every waiting value, and says so when there is none" $ do
        s <- bookCreated
        let
            listed waiting = T.unlines (noticeLines (outcomeNotice (presentPending Japanese s waiting)))
        listed [(WaitingValues ((mkId 7, 3) :| [(mkId 7, 4)]), [BranchesRemain])]
            `shouldSatisfy` \t -> all (`T.isInfixOf` t) ["[3]", "[4]", "分岐"]
        listed [] `shouldSatisfy` T.isInfixOf "ありません"
    it "owl redact --pending takes no record and no reason" $ do
        snd <$> redactionCommand ["--pending"] `shouldBe` Just ListPendingAction
        redactionCommand ["--pending", "TX-1"] `shouldBe` Nothing
        redactionCommand ["--pending", "--yes"] `shouldBe` Nothing
