{- | 帳簿を eyrie の記録として作り、書き、開く（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1）。

記録の鍵は、置き場に入れてから書く。封筒は書いた後に作る。書いた後に止まっても、次に開いたときに、足りない封筒を作る。
-}
module Infrastructure.Lineage.Recording
    ( OpenLineage (..)
    , Trouble (..)
    , Founding (..)
    , foundLineage
    , openLineage
    , Statement (..)
    , Through (..)
    , recordIn
    , deliver
    , agreedOn
    , wordingOf
    , readBook
    )
where

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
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
import Domain.Authority.Recorded (Unmatched)
import Domain.Authority.Speaker (Speaker, speakerOf)
import Domain.Book.Step (Judged (..), Refusal (..))
import Domain.Book.Step.Claiming (Claim (..), claimAs)
import Domain.Book.Step.Directory (exchangeKeys)
import Domain.Event (DomainEvent)
import Domain.Membership (memberExchangeKeyBytes, memberSigningKeyBytes)
import Domain.Shared.Actor (Actor)
import Infrastructure.Crypto.KeyStore (KeyStoreError)
import Infrastructure.Crypto.Recovery.Code (RecoveryCode)
import Infrastructure.Lineage.Application
import Infrastructure.Lineage.Chronicle (Chronicle, chronicleOf)
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Planning
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Lineage.Ruling (standingFrom)
import Infrastructure.Lineage.Signing (keySigner)
import Infrastructure.Lineage.Spoken
import Infrastructure.Lineage.Unveil (Wording, wordingIn)

import Domain.Authority qualified as Owl


type BookRecord s = Record s Grant Spoken (Judged CommitId) Objection


-- | 開いた帳簿。どの記録かの目印は、外へ出さない。
data OpenLineage = forall s. OpenLineage (BookRecord s)


data Trouble
    = KeysUnavailable KeyStoreError
    | -- | この端末の鍵がない
      NoDeviceKey
    | -- | 復旧の鍵に封をできない
      CodeNotSealed String
    | NotAttached StoreFailure
    | NotOpened OpenFailure
    | -- | 値を読めない
      NotRead Misread
    | NotPlanned Unplanned
    | NotRecorded (AppendFailure Grant Objection)
    | -- | 使おうとした復旧の鍵が、もう有効でない。使い終えたか、この帳簿のものではない
      RecoverySpent
    | -- | 分かれた記録が合わないので、続きを一つに決められない
      InConflict
    deriving stock Show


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
                (bookApplication org Map.empty)
                (custodyOf desk)
                at
                record
                0
                signer
                draft
                (pure . OpenLineage . result)
    held <$ deliver desk at held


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
                (bookApplication org Map.empty)
                (custodyOf desk)
                at
                (pure . OpenLineage . result)
    held <$ liftIO (runExceptT (deliver desk at held))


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


-- | 続けて書く。合わせられる先端が二つ以上あれば、先に合わせる。
recordIn :: Desk -> Store -> OpenLineage -> Statement -> IO (Either Trouble OpenLineage)
recordIn desk at (OpenLineage before') statement = runExceptT do
    signer <- case through statement of
        ThisDevice -> signerAt desk
        Recovering key _ _ -> pure (keySigner (recoverySecret key))
    r <- joined claiming before'
    (parent, judged) <- soleHead r
    speaker <-
        maybe (throwError (NotPlanned (Unspeakable "人でない主体は書けない"))) pure (speakerOf (actingAs statement))
    now <- maybe (throwError InConflict) pure (authorityOf (calculated r) (refersTo parent))
    claim <- claiming now
    let
        -- 先端は一つなので、採用された記録は、どれもその祖先である
        knows' i = any isAdopted (judgementOf (calculated r) i)
        planWith key =
            planned
                (Eyrie.Standpoint (refersTo parent) knows' now)
                (judgedDirectory judged)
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
    deliver desk at (OpenLineage after)
    OpenLineage <$> liftIO (tidied after)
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
tidied :: BookRecord s -> IO (BookRecord s)
tidied r
    | isPackDue r = either (const r) result <$> pack r
    | otherwise = pure r


-- | 復旧の鍵だけで書く。端末の権限を混ぜると、端末の失効で、復旧まで外れてしまう。
claimOf :: RecoveryKey -> Authority Grant -> Maybe (Claim Who)
claimOf key now =
    listToMaybe
        [ Claim (whoIs p) (Map.singleton (whoIs p) (Set.singleton Owl.Recovery)) []
        | (p, granted) <- Map.toList (activePrincipals now)
        , Just key' <- [RecoveryVerifier <$> recoveryVerifier key]
        , keyIn granted == Just key'
        ]


-- | 合わせられる先端が二つ以上あれば、一つに合わせる。
joined
    :: (Authority Grant -> ExceptT Trouble IO (Claim Who))
    -> BookRecord s
    -> ExceptT Trouble IO (BookRecord s)
joined claiming r = case reading (calculated r) of
    Conflicted _ -> throwError InConflict
    Agreed heads _
        | Set.size heads < 2 -> pure r
        | otherwise -> do
            now <-
                maybe (throwError InConflict) pure (Set.lookupMin heads >>= authorityOf (calculated r))
            self <- claiming now
            written (mergeHeads r (principalOf (author self)))


soleHead :: BookRecord s -> ExceptT Trouble IO (CommitRef s, Judged CommitId)
soleHead r = case (reading (calculated r), Set.toList (position r)) of
    (Agreed _ state, [parent]) -> pure (parent, state)
    _ -> throwError InConflict


-- | 合わせた状態。合わなければ、ない。
agreedOn :: OpenLineage -> Maybe (Judged CommitId)
agreedOn (OpenLineage r) = case reading (calculated r) of
    Agreed _ state -> Just state
    Conflicted _ -> Nothing


{- | 記録の鍵の、足りない封筒を作って置く。

渡す相手は、記録の中の受け渡しの操作だけが決める。いまも有効な主体に限る。失効した端末は、失効の前の鍵をすでに持っている。
相手の公開鍵は、名簿か、復旧の鍵が署名した付帯物から引く。
-}
deliver :: Desk -> Store -> OpenLineage -> ExceptT Trouble IO ()
deliver desk at (OpenLineage r) = do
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


written :: IO (Either (AppendFailure Grant Objection) (Done a)) -> ExceptT Trouble IO a
written = fmap result . withExceptT NotRecorded . ExceptT


whoseStanding :: Authority Grant -> Owl.Standing Who
whoseStanding now = Owl.Standing (whose (Owl.active known)) (whose (Owl.enrolled known))
    where
        known = standingFrom permitted now
        whose = Map.mapKeysMonotonic whoIs


-- | 目印から文を引く表。
wordingOf :: OpenLineage -> IO (Either Trouble Wording)
wordingOf (OpenLineage r) = first NotRead <$> wordingIn r


-- | 画面と問い合わせが読む形にする。
readBook :: Desk -> OpenLineage -> IO (Either Trouble Chronicle)
readBook desk (OpenLineage r) = case reading (calculated r) of
    Agreed _ judged -> first NotRead <$> chronicleOf (deskBook desk) judged r
    Conflicted _ -> pure (Left InConflict)
