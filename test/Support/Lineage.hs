-- | 実際の鍵・暗号・保存先で作った帳簿。画面と同じように、端末の鍵を作り、ユースケースの答えを記録する。
module Support.Lineage
    ( Made (..)
    , making
    , makingAt
    , stateIn
    , saying
    , purchasing
    )
where

import Control.Monad (foldM)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Eyrie (localStore)
import System.Directory (createDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Actor.Registry (OrganizationId)
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book (BookId, BookState, bookIdentity, bookMembership, emptyBookState)
import Domain.Book.Settings (bookId)
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent)
import Domain.Membership (OrganizationFounder (..), membershipOrganization)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.Recovery (newRecoveryCode)
import Infrastructure.Crypto.Recovery.Code (RecoveryCode)
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Membership (ensurePeerKeys)
import Support.AppFixtures
import Support.Fixtures
import Support.Store (memoryKeyStore)
import Support.TempDir (withTempDir)


-- | 作り終えた帳簿と、その置き場と、復旧に要るもの。
data Made = Made {
    folder :: FilePath
    , desk :: Desk
    , organization :: OrganizationId
    , code :: RecoveryCode
    , recovery :: RecoveryKey
    , created :: BookState
    -- ^ 作成のユースケースが返した状態
    , createdEvents :: NonEmpty DomainEvent
    , held :: OpenLineage
    }


-- | 実際の画面と同じように、端末の鍵を作り、ユースケースの答えを記録する。
making :: (Made -> IO a) -> IO a
making = makingAt id


-- | 鍵の置き場などを変えた机で作る。
makingAt :: (Desk -> Desk) -> (Made -> IO a) -> IO a
makingAt changing act = withTempDir \parent -> do
    let
        place = parent </> "record"
        env = envOn 1
    createDirectory place
    keys <- memoryKeyStore
    firstKey <- newRecoveryKey
    recovering <- newRecoveryCode
    let
        book = freshId 1 env :: BookId
        Id bookRaw = book
        Id peerRaw = dummyPeer
    (signing, exchange) <- ensurePeerKeys keys bookRaw peerRaw >>= expectRight "端末の鍵"
    verifier <- expectJust "復旧の公開鍵" (recoveryVerifier firstKey)
    founding <-
        expectCommitted
            ( createBook
                env {envFounder = Just (OrganizationFounder dummyPeer verifier signing exchange)}
                emptyBookState
                createRequest
            )
    let
        here = changing (Desk book dummyPeer keys)
    fmap bookId (bookIdentity (committedState founding)) `shouldBe` Just book
    org <- expectJust "組織" (membershipOrganization (bookMembership (committedState founding)))
    founded <-
        foundLineage
            org
            here
            (localStore place)
            (Founding (SaidToBe "owner") (envRecordedAt env) (committedEvents founding) recovering firstKey)
            >>= expectRight "作成"
    act
        (Made place here org recovering firstKey (committedState founding) (committedEvents founding) founded)


stateIn :: OpenLineage -> IO BookState
stateIn = fmap judgedBook . expectJust "合わせた状態" . agreedOn


-- | この端末から、名乗りだけで書く。
saying :: NonEmpty DomainEvent -> Statement
saying events =
    Statement {
        through = ThisDevice
        , actingAs = declaredUser "owner"
        , begunWith = Nothing
        , invitedAs = Nothing
        , statedAt = envRecordedAt (envOn 2)
        , stating = events
        , erasingValues = []
        , signerFor = const Nothing
        }


-- | 仕入を続けて @count@ 件書く。最後の状態と、書き終えた帳簿を返す。
purchasing :: Made -> Int -> IO (BookState, OpenLineage)
purchasing made count = foldM one (created made, held made) [2 .. fromIntegral count + 1]
    where
        one (state, book) seed = do
            committed <- expectCommitted (recordTransaction (envOn seed) state purchase)
            events <- expectJust "イベント" (nonEmpty (toList (committedEvents committed)))
            after' <-
                recordIn (desk made) (localStore (folder made)) book (saying events) >>= expectRight "記録"
            pure (committedState committed, after')
