{- | 帳簿を eyrie の記録として作り、書き、開く（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1）。

記録の鍵は、置き場に入れてから書く。封筒は書いた後に作る。書いた後に止まっても、次に開いたときに、足りない封筒を作る。
-}
module Infrastructure.Lineage.Recording
    ( OpenLineage (..)
    , openedBook
    , warningsOf
    , Notice (..)
    , noticesOf
    , noticed
    , Trouble (..)
    , lackedKeys
    , lackedToOpen
    , Founding (..)
    , foundLineage
    , openLineage
    , Statement (..)
    , Through (..)
    , recordIn
    , deliver
    , tidied
    , agreedOn
    , wordingOf
    , readBook
    , readOn
    , attestNow
    , registered
    )
where

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.Foldable (find, for_, toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Time.Clock (UTCTime)
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified

import Domain.Actor.Registry (CredentialId, OrganizationId)
import Domain.Authority.Key
import Domain.Authority.Recorded (Name (DeviceName), Unmatched, standingAs)
import Domain.Authority.Speaker (Speaker, speakerOf)
import Domain.Book.Step (Judged (..), Refusal (..))
import Domain.Book.Step.Claiming (Claim (..), claimAs)
import Domain.Book.Step.Directory (exchangeKeys)
import Domain.Event (DomainEvent)
import Domain.Membership (PeerId, memberExchangeKeyBytes, memberSigningKeyBytes)
import Domain.Shared.Actor (Actor)
import Infrastructure.Crypto.Recovery.Code (RecoveryCode)
import Infrastructure.Lineage.Application
import Infrastructure.Lineage.Chronicle (Chronicle, chronicleOf, followed)
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Line
import Infrastructure.Lineage.Planning
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Lineage.Ruling (standingFrom)
import Infrastructure.Lineage.Signing (keySigner)
import Infrastructure.Lineage.Spoken
import Infrastructure.Lineage.Trouble
import Infrastructure.Lineage.Unveil (Wording, wordingIn)

import Domain.Authority qualified as Owl


-- | 帳簿を作るのに要るもの。
data Founding = Founding {
    foundedBy :: Speaker
    , foundedAt :: UTCTime
    , foundingEvents :: NonEmpty DomainEvent
    , recoveryCode :: RecoveryCode
    , firstRecovery :: RecoveryKey
    }


{- | 帳簿を作る。復旧の鍵の付帯物を、記録より先に置く。

順を逆にすると、記録だけができて止まったときに、復旧できない帳簿が残る。先に置いた付帯物だけが残っても、帳簿はまだない。
-}
foundLineage :: OrganizationId -> Desk -> Store -> Founding -> IO (Either Trouble OpenLineage)
foundLineage org desk at founding = runExceptT do
    record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
    signer <- signerAt desk
    sealed <-
        withExceptT
            CodeNotSealed
            (ExceptT (sealedRecovery record (recoveryCode founding) (firstRecovery founding)))
    key <- withExceptT KeysUnavailable (ExceptT (newRecordKey desk))
    plan <-
        planning
            ( plannedFounding
                (Fresh (Just key) Nothing)
                (foundedBy founding)
                (foundedAt founding)
                (foundingEvents founding)
            )
    draft <- planning (draftOf (const Nothing) [] plan)
    withExceptT NotAttached (ExceptT (attach at [sealed]))
    held <-
        withExceptT NotRecorded . ExceptT $
            withNewRecord
                (bookApplication (deskBook desk) org Map.empty)
                (custodyOf desk)
                at
                record
                0
                signer
                draft
                (pure . openedBook)
    delivered <- liftIO (runExceptT (deliver desk at held))
    let
        held' = either (const (noticed [DeliveryFailed] held)) (const held) delivered
    liftIO (attestNow desk held') >>= \case
        Right () -> pure held'
        Left (NotAttested NoKeyToShare) -> pure (noticed [AttestationSkipped] held')
        Left (NotAttested NotEnrolled) -> pure (noticed [AttestationSkipped] held')
        Left _ -> pure (noticed [AttestationFailed] held')


{- | 開く。先に、手元の封筒から足りない鍵を取り込む。

開いた後に、渡すと決まっているのに封筒がない相手の分を作る。封筒を置けなくても、帳簿は開ける。
-}
openLineage :: OrganizationId -> Desk -> Store -> IO (Either Trouble OpenLineage)
openLineage org desk at = runExceptT do
    attached <- toList . attachedOnes <$> withExceptT NotAttached (ExceptT (attachedTo at))
    _ <- withExceptT KeysUnavailable (ExceptT (takeDelivered desk attached))
    held <-
        withExceptT NotOpened . ExceptT $
            withRecord
                Compared
                (bookApplication (deskBook desk) org Map.empty)
                (custodyOf desk)
                at
                (pure . openedBook)
    _ <- liftIO (runExceptT (deliver desk at held))
    compared desk held


-- | 誰の鍵で書くか。
data Through
    = ThisDevice
    | -- | 復旧の鍵。使えば終わるので、次の鍵と、それに封をする新しい復旧コードを、必ず添える
      Recovering RecoveryKey RecoveryCode RecoveryKey


-- | 続けて書くもの。
data Statement = Statement {
    through :: Through
    , actingAs :: Actor
    , begunWith :: Maybe CredentialId
    -- ^ サインインを始めたパスキー
    , statedAt :: UTCTime
    , stating :: NonEmpty DomainEvent
    , erasingValues :: [ValueRef]
    , signerFor :: VerifyingKey -> Maybe Signer
    -- ^ 著者のほかに署名する主体
    }


{- | 続けて書く。合わせられる先端が二つ以上あれば、先に合わせる。合わなければ、この端末の系列の先に書く
（'Infrastructure.Lineage.Line.lineFor'）。
-}
recordIn :: Desk -> Store -> OpenLineage -> Statement -> IO (Either Trouble OpenLineage)
recordIn desk at lineage@(OpenLineage before' _) statement = runExceptT do
    signer <- case through statement of
        ThisDevice -> signerAt desk
        Recovering key _ _ -> pure (keySigner (recoverySecret key))
    Line r parent directory now <- lineFor (deskPeer desk) (stating statement) claiming before'
    speaker <-
        maybe (throwError (NotPlanned (Unspeakable "人でない主体は書けない"))) pure (speakerOf (actingAs statement))
    claim <- claiming now
    let
        planWith key =
            planned
                (Eyrie.Standpoint (refersTo parent) (precedes r parent) now)
                directory
                (Fresh key (succeeding >>= recoveryVerifier . snd))
                speaker
                (statedAt statement)
                (stating statement)
                claim
    plan <- case planWith Nothing of
        -- 新しい鍵は、要るときにだけ作る。書けずに終わっても、使わない鍵が置き場に残るだけである
        Left NeedsRecordKey ->
            withExceptT KeysUnavailable (ExceptT (newRecordKey desk)) >>= planning . planWith . Just
        first' -> planning first'
    draft <- planning (draftOf (signerFor statement) (erasingValues statement) plan)
    record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
    for_ succeeding \(code, next) -> do
        sealed <- withExceptT CodeNotSealed (ExceptT (sealedRecovery record code next))
        withExceptT NotAttached (ExceptT (attach at [sealed]))
    after <- written (append r parent (principalOf (author claim)) signer draft)
    let
        now' = noticed (noticesOf lineage) (openedBook after)
    delivered <- liftIO (runExceptT (deliver desk at now'))
    settled <- liftIO (tidied (either (const (noticed [DeliveryFailed] now')) (const now') delivered))
    liftIO (attestNow desk settled) >>= \case
        Right () -> pure settled
        Left (NotAttested NoKeyToShare) -> pure (noticed [AttestationSkipped] settled)
        Left (NotAttested NotEnrolled) -> pure (noticed [AttestationSkipped] settled)
        Left _ -> pure (noticed [AttestationFailed] settled)
    where
        succeeding = case through statement of
            ThisDevice -> Nothing
            Recovering _ code next -> Just (code, next)
        claiming now = case through statement of
            ThisDevice ->
                unmatched (claimAs (whoseStanding now) (deskPeer desk) (actingAs statement) (begunWith statement))
            Recovering key _ _ -> maybe (throwError RecoverySpent) pure (claimOf key now)


{- | 増えた記録を、一つのファイルにまとめる（11-owl-interplay.md 11.10）。

まとめられなくても、書いた記録は残っている。目安に達したままなので、次に書いたときにもう一度まとめる。
-}
tidied :: OpenLineage -> IO OpenLineage
tidied lineage@(OpenLineage r _)
    | isPackDue r = either (const lineage) (noticed (noticesOf lineage) . openedBook) <$> pack r
    | otherwise = pure lineage


-- | 復旧の鍵だけで書く。端末の権限を混ぜると、端末の失効で、復旧まで外れてしまう。
claimOf :: RecoveryKey -> Authority Grant -> Maybe (Claim Who)
claimOf key now =
    listToMaybe
        [ Claim (whoIs p) (Map.singleton (whoIs p) (Set.singleton Owl.Recovery)) []
        | (p, granted) <- Map.toList (activePrincipals now)
        , Just key' <- [RecoveryVerifier <$> recoveryVerifier key]
        , keyIn granted == Just key'
        ]


-- | 合わせた状態。合わなければ、ない。
agreedOn :: OpenLineage -> Maybe (Judged CommitId)
agreedOn (OpenLineage r _) = case reading (calculated r) of
    Agreed _ state -> Just state
    Conflicted _ -> Nothing


{- | 記録の鍵の、足りない封筒を作って置く。

渡す相手は、記録の中の受け渡しの操作だけが決める。いまも有効な主体に限る。失効した端末は、失効の前の鍵をすでに持っている。
相手の公開鍵は、名簿か、復旧の鍵が署名した付帯物から引く。
-}
deliver :: Desk -> Store -> OpenLineage -> ExceptT Trouble IO ()
deliver desk at (OpenLineage r _) = do
    record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
    attached <- toList . attachedOnes <$> withExceptT NotAttached (ExceptT (attachedTo at))
    let
        recoveries = recoveryRecipients record attached
        addresses = \case
            DeviceVerifier key -> Map.findWithDefault Set.empty (memberSigningKeyBytes key) devices
            RecoveryVerifier key -> foldMap Set.singleton (Map.lookup key recoveries)
            _ -> Set.empty
        wanted =
            Set.fromList
                [ Addressed name to
                | now <- heads
                , (name, among) <- Map.toList (keyHolders now)
                , grants' <- Map.elems (Map.restrictKeys (activePrincipals now) among)
                , Just key <- [keyIn grants']
                , to <- Set.toList (addresses key)
                ]
    missing <- withExceptT KeysUnavailable (ExceptT (wrapMissing desk attached wanted))
    withExceptT NotAttached (ExceptT (attach at missing))
    where
        heads = mapMaybe (authorityOf (calculated r)) (Set.toList (adoptedHeads (calculated r)))
        directories = case reading (calculated r) of
            Agreed _ state -> [judgedDirectory state]
            Conflicted conflict -> map judgedDirectory (Map.elems (branches conflict))
        devices :: Map ByteString (Set ByteString)
        devices =
            Map.unionsWith
                Set.union
                [ Map.fromList
                    [ (memberSigningKeyBytes signing, Set.map memberExchangeKeyBytes exchange)
                    | (signing, exchange) <- Map.toList (exchangeKeys directory)
                    ]
                | directory <- directories
                ]


signerAt :: Desk -> ExceptT Trouble IO Signer
signerAt desk = withExceptT KeysUnavailable (ExceptT (deviceSigner desk)) >>= maybe (throwError NoDeviceKey) pure


planning :: Either Unplanned a -> ExceptT Trouble IO a
planning = liftEither . first NotPlanned


unmatched :: Either Unmatched a -> ExceptT Trouble IO a
unmatched = liftEither . first (NotPlanned . NotEntitled . NotInForce)


written :: IO (Either (AppendFailure Grant Objection) (Done a)) -> ExceptT Trouble IO (Done a)
written = withExceptT NotRecorded . ExceptT


whoseStanding :: Authority Grant -> Owl.Standing Who
whoseStanding now = Owl.Standing (whose (Owl.active known)) (whose (Owl.enrolled known))
    where
        known = standingFrom permitted now
        whose = Map.mapKeysMonotonic whoIs


-- | 目印から文を引く表。
wordingOf :: OpenLineage -> IO (Either Trouble Wording)
wordingOf (OpenLineage r _) = first NotRead <$> wordingIn r


{- | 画面と問い合わせが読む形にする。

合わない間は、この端末の系列だけを読む。合わない二つを一つの帳簿に見せかけない。ほかの系列の先端は 'beyond' に入る。
-}
readBook :: Desk -> OpenLineage -> IO (Either Trouble Chronicle)
readBook desk (OpenLineage r _) = runExceptT do
    (range, judged) <- case reading (calculated r) of
        Agreed _ state -> pure (wholeRange r, state)
        Conflicted conflict -> do
            (top, state) <- ownLine (deskPeer desk) r conflict
            pure ((wholeRange r) {upTo = Set.singleton top}, state)
    withExceptT NotRead (ExceptT (chronicleOf (deskBook desk) range judged r))


-- | この端末が書いた後に、書く前に読んだものへ続きを足す。足せなければ、読み直す（'followed'）。
readOn :: Desk -> Chronicle -> OpenLineage -> IO (Either Trouble Chronicle)
readOn desk earlier lineage@(OpenLineage r _) =
    followed (deskBook desk) earlier r >>= maybe (readBook desk lineage) (pure . first NotRead)


{- | ここまで進んだと証言し、控えをOSの資格情報の保管場所に置く（11-owl-interplay.md 11.10）。

記録・やり取り・捨てた後のどれでも呼ぶ。忘れると、帳簿のフォルダごと巻き戻されても気付けない。
-}
attestNow :: Desk -> OpenLineage -> IO (Either Trouble ())
attestNow desk (OpenLineage r _) = runExceptT do
    me <- registered r (deskPeer desk)
    signer <- signerAt' desk
    outside <- withExceptT KeysUnavailable (ExceptT (witnessCopy desk))
    bytes <- withExceptT NotAttested (ExceptT (attest r me signer (foldMap (pure . convert) outside)))
    withExceptT KeysUnavailable (ExceptT (keepWitnessCopy desk (convert bytes)))
    where
        signerAt' d =
            liftIO (deviceSigner d) >>= \case
                Right (Just signer) -> pure signer
                Right Nothing -> throwError NoDeviceKey
                Left e -> throwError (KeysUnavailable e)


-- | その端末の登録。いま記録を渡す相手であるものを選ぶ。
registered :: Record s Grant event state violation -> PeerId -> ExceptT Trouble IO Principal
registered r peer = maybe (throwError (NotShared NotServed)) pure (find (serves r) candidates)
    where
        candidates =
            foldMap
                (\now -> standingAs (standingFrom permitted now) (DeviceName peer))
                (mapMaybe (authorityOf (calculated r)) (Set.toList (adoptedHeads (calculated r))))


{- | 開いたときに、控えと比べる（11-owl-interplay.md 11.10）。

控えより古ければ巻き戻しの注意を、控えがなければ確かめられない注意を付ける。
一致したことにはしない。
-}
compared :: Desk -> OpenLineage -> ExceptT Trouble IO OpenLineage
compared desk lineage@(OpenLineage r _) =
    liftIO (runExceptT (registered r (deskPeer desk))) >>= \case
        Left _ -> pure (noticed [ControlUnconfirmed] lineage)
        Right me -> comparedWith desk lineage me


comparedWith :: Desk -> OpenLineage -> Principal -> ExceptT Trouble IO OpenLineage
comparedWith desk lineage@(OpenLineage r _) me = do
    outside <- withExceptT KeysUnavailable (ExceptT (witnessCopy desk))
    progress <-
        liftIO (compareWith r me (convert <$> outside)) >>= \case
            Right progress -> pure progress
            Left _ -> pure Unconfirmed
    pure $ case progress of
        BeforeControl -> noticed [BehindControl] lineage
        Unconfirmed -> noticed [ControlUnconfirmed] lineage
        _ -> lineage
