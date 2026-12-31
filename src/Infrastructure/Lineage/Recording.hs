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
    , openLineageAt
    , recoveryConflicts
    , chooseRecovery
    , reconsiderRecovery
    , recordAttachments
    , recordAttachmentsNamed
    , attachRecordAttachments
    , recordKeyNameFor
    , Statement (..)
    , Through (..)
    , PlannedRecord
    , planIn
    , plannedCosigners
    , recordPlanned
    , recordIn
    , recordErasure
    , recoveryKeyFor
    , deliver
    , delivering
    , tidied
    , agreedOn
    , wordingOf
    , readBook
    , readOn
    , readBranches
    )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Time.Clock (UTCTime)
import Eyrie hiding (Judged, Refusal, Signed (..), Standpoint (..), Trouble)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified
import Eyrie.Access qualified as Access
import Eyrie.Definition qualified as Definition

import Domain.Actor.Registry (ActorId, CredentialId, InvitationId, OrganizationId)
import Domain.Authority.Key
import Domain.Authority.Recorded (Name (DeviceName), Unmatched)
import Domain.Authority.Speaker (Speaker (..), speakerOf)
import Domain.Book.Step (Judged (..), Refusal (..))
import Domain.Book.Step.Claiming (Claim (..), claimAs)
import Domain.Book.Step.Directory (exchangeKeys)
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), memberExchangeKeyBytes, memberSigningKeyBytes)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Codec.Remark (Remark (..), toRemark)
import Infrastructure.Crypto.Recovery.Code (RecoveryCode)
import Infrastructure.Lineage.Application
import Infrastructure.Lineage.Attesting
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
                (bindRecord (bookApplication (deskBook desk) org Map.empty) (custodyOf desk) at)
                record
                (Founder 0 signer)
                draft
                (pure . openedBook)
    liftIO (afterWriting desk at held)


{- | 開く。先に、手元の封筒から足りない鍵を取り込む。

開いた後に、渡すと決まっているのに封筒がない相手の分を作る。封筒を置けなくても、帳簿は開ける。
-}
openLineage :: OrganizationId -> Desk -> Store -> IO (Either Trouble OpenLineage)
openLineage = openLineageAt Compared


openLineageAt :: Depth -> OrganizationId -> Desk -> Store -> IO (Either Trouble OpenLineage)
openLineageAt depth org desk at = runExceptT do
    attached <- toList . attachedOnes <$> withExceptT NotAttached (ExceptT (attachedTo at))
    _ <- withExceptT KeysUnavailable (ExceptT (takeDelivered desk attached))
    held <-
        withExceptT selectionTrouble . ExceptT $
            withRecordChoosing
                depth
                (bindRecord (bookApplication (deskBook desk) org Map.empty) (custodyOf desk) at)
                (savedSelections desk)
                ( \done ->
                    pure
                        ( completed done \_ r ->
                            noticed [RecoveryDiverged | not (Map.null (Access.selectedUses r))] (openedBook done)
                        )
                )
    -- 通常は読める範囲を返すが、全検査では一部だけの状態を成功としない。
    case held of
        OpenLineage r _ ->
            when (depth == Whole && not (null (problems r))) (throwError (IncompleteRecord (lackedKeys held)))
    liftIO (delivering desk at held >>= compared desk)


selectionTrouble :: SelectionFailure Trouble -> Trouble
selectionTrouble = \case
    SelectionOpenFailed _ failure -> NotOpened failure
    SelectionReadFailed _ failure -> failure
    OutsideCandidates {} -> InConflict
    AlreadySelected -> InConflict


openWithChoices
    :: Depth -> OrganizationId -> Desk -> Store -> Map Principal CommitId -> ExceptT Trouble IO OpenLineage
openWithChoices depth org desk at choices =
    withExceptT NotOpened . ExceptT $
        withRecord
            depth
            (bindRecord (bookApplication (deskBook desk) org choices) (custodyOf desk) at)
            (pure . openedBook)


recoveryConflicts :: OpenLineage -> Map Principal (Set CommitId)
recoveryConflicts (OpenLineage r _) = contested (calculated r)


-- | 選択は記録に実在する使用に限る。控えが指す記録が未着なら、勝手に別の使用を選ばない。
reconsiderRecoveryAt
    :: Depth -> OrganizationId -> Desk -> Store -> OpenLineage -> ExceptT Trouble IO OpenLineage
reconsiderRecoveryAt depth org desk at held = do
    choices <- ExceptT (savedSelections desk (recoveryConflicts held))
    if Map.null choices
        then pure held
        else noticed (RecoveryDiverged : noticesOf held) <$> openWithChoices depth org desk at choices


savedSelections
    :: Desk -> Map Principal (Set CommitId) -> IO (Either Trouble (Map Principal CommitId))
savedSelections desk candidates = runExceptT $ Map.mapMaybe id <$> Map.traverseWithKey selected candidates
    where
        selected principal uses = do
            saved <- withExceptT KeysUnavailable (ExceptT (recoveryChoice desk principal))
            pure (saved >>= \raw -> listToMaybe [i | i <- Set.toList uses, commitIdBytes i == raw])


reconsiderRecovery
    :: OrganizationId -> Desk -> Store -> OpenLineage -> IO (Either Trouble OpenLineage)
reconsiderRecovery org desk at = runExceptT . reconsiderRecoveryAt Compared org desk at


chooseRecovery
    :: OrganizationId -> Desk -> Store -> Principal -> CommitId -> IO (Either Trouble OpenLineage)
chooseRecovery org desk at principal chosen = runExceptT do
    initial <- openWithChoices Whole org desk at Map.empty
    when
        (not (Set.member chosen (Map.findWithDefault Set.empty principal (recoveryConflicts initial))))
        (throwError InConflict)
    withExceptT KeysUnavailable (ExceptT (keepRecoveryChoice desk principal chosen))
    reconsiderRecoveryAt Whole org desk at initial


-- | 記録に付いている付帯物を読む。付帯物の内容の検証は利用側が行う。
recordAttachments :: Store -> OpenLineage -> IO (Either Trouble [Attachment])
recordAttachments at (OpenLineage _ _) =
    first NotAttached . fmap (Map.elems . attachedOnes) <$> attachedTo at


-- | 付帯物名も含めて読む。相手が同じ抹消証明を持つか確かめるために使う。
recordAttachmentsNamed :: Store -> OpenLineage -> IO (Either Trouble (Map Eyrie.Name Attachment))
recordAttachmentsNamed at (OpenLineage _ _) =
    first NotAttached . fmap attachedOnes <$> attachedTo at


-- | 検証済みの付帯物を追記する。同じ付帯物は Eyrie が内容名で重複を除く。
attachRecordAttachments :: Store -> OpenLineage -> [Attachment] -> IO (Either Trouble OpenLineage)
attachRecordAttachments at lineage ones =
    attach at ones >>= \case
        Left failure -> pure (Left (NotAttached failure))
        Right () -> pure (Right lineage)


-- | 指定した Tx の暗号化に使った記録鍵の名前。Seal の鍵導出に使う。
recordKeyNameFor :: OpenLineage -> Id 'KTx -> IO (Either StoreFailure (Maybe KeyName))
recordKeyNameFor (OpenLineage r _) tx =
    foldCommits r (wholeRange r) findTransaction [] >>= \case
        Left _ -> pure (Left (Faulty "record history is unreadable"))
        Right [] -> pure (Right Nothing)
        Right [wanted] -> case locate r wanted of
            Nothing -> pure (Left (Faulty "record history moved while reading"))
            Just ref ->
                Access.keyNameAt r ref >>= \case
                    Left (Access.CannotOffer (OfferUnread failure)) -> pure (Left failure)
                    Left (Access.CannotOffer OfferMoved) -> pure (Left (Faulty "record envelope moved while reading"))
                    Left (Access.CannotOffer (OfferLocked _)) -> pure (Left (Faulty "record envelope key is unavailable"))
                    Left Access.UnreadableHeader -> pure (Left (Faulty "record envelope is unreadable"))
                    Left Access.DifferentKeys -> pure (Left (Faulty "record key headers disagree"))
                    Left Access.WithheldEnvelope -> pure (Right Nothing)
                    Right key -> pure (Right key)
        Right _ -> pure (Left (Faulty "transaction identifier is ambiguous"))
    where
        findTransaction found one =
            let
                commit = identity (judgedFootprint one)
            in
                if txOf commit == tx then commit : found else found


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
    , invitedAs :: Maybe (ActorId, InvitationId)
    -- ^ 招待で参加するなら、その利用者と招待
    , statedAt :: UTCTime
    , stating :: NonEmpty DomainEvent
    , erasingValues :: [ValueRef]
    , signerFor :: VerifyingKey -> Maybe Signer
    -- ^ 著者のほかに署名する主体
    }


{- | 書くと決めた記録。書く先端と、使う権限と、付ける操作が決まっている。

署名する者は、まだ決めていない。連名する主体（'plannedCosigners'）を見て、呼び出し側が
署名の手段を用意してから 'recordPlanned' で書く。承認の対象は、eyrie が署名のときに渡す
署名文そのものである。計画の時点では、まだ決まらない（記録の名前と値のソルトが入るため）。
-}
data PlannedRecord
    = forall s.
        PlannedRecord
        (Line s)
        Planned
        Principal
        Through
        [ValueRef]
        [Notice]


-- | 連名する主体と、その公開鍵。著者は含まない。
plannedCosigners :: PlannedRecord -> Map Enrollee VerifyingKey
plannedCosigners (PlannedRecord _ plan _ _ _ _) = cosigners plan


{- | 続けて書くものを計画する。合わせられる先端が二つ以上あれば、先に合わせる。合わなければ、
この端末の系列の先に書く（'Infrastructure.Lineage.Line.lineFor'）。

ここで断るものは、署名を求める前に断る。確定できない操作に、本人の確認を求めないためである。
-}
renewing :: Statement -> Bool
renewing statement = case through statement of
    Recovering {} -> True
    ThisDevice ->
        any
            ( \case
                MembershipEvent (DataKeyRotated _) -> True
                MembershipEvent (OwnerRecovered {}) -> True
                _ -> False
            )
            (stating statement)


planIn :: Desk -> OpenLineage -> Statement -> IO (Either Trouble PlannedRecord)
planIn desk lineage@(OpenLineage before' _) statement = runExceptT do
    -- 新しい鍵で封じられた記録が鍵待ちなら、古い鍵では何も書かない（CR4）。
    -- 復旧と鍵の更新そのものは、新しい鍵を作る側なので書ける
    when
        ( any (\held -> case need held of Key _ -> True; _ -> False) (Map.elems (waiting before'))
            && not (renewing statement)
        )
        (throwError (NeedsNewKey (stating statement)))
    line@(Line r parent directory now merging) <-
        lineFor (deskPeer desk) (stating statement) claiming before'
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
    pure
        ( PlannedRecord
            line
            plan
            (principalOf (author claim))
            (through statement)
            (erasingValues statement)
            (noticesOf lineage <> map StorageNotice merging)
        )
    where
        succeeding = case through statement of
            ThisDevice -> Nothing
            Recovering _ code next -> Just (code, next)
        claiming now = case through statement of
            ThisDevice ->
                unmatched
                    ( claimAs
                        (whoseStanding now)
                        (deskPeer desk)
                        (actingAs statement)
                        (begunWith statement)
                        (invitedAs statement)
                    )
            Recovering key _ _ -> maybe (throwError RecoverySpent) pure (claimOf key now)


{- | 計画した記録を書く。連名する主体の署名は、@signerOf@ で用意する。

署名は eyrie が記録を組み立てるときに求める。求める署名文への応答が、そのまま承認と
所有の証明になる。署名を得られなければ、何も書かない。
-}
recordPlanned
    :: Desk -> Store -> PlannedRecord -> (VerifyingKey -> Maybe Signer) -> IO (Either Trouble OpenLineage)
recordPlanned desk at (PlannedRecord (Line r parent _ _ _) plan author' through' erasing warned) signerOf =
    runExceptT do
        signer <- case through' of
            ThisDevice -> signerAt desk
            Recovering key _ _ -> pure (keySigner (recoverySecret key))
        draft <- planning (draftOf signerOf erasing plan)
        record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
        for_ succeeding \(code, next) -> do
            sealed <- withExceptT CodeNotSealed (ExceptT (sealedRecovery record code next))
            withExceptT NotAttached (ExceptT (attach at [sealed]))
        after <- written (append r parent author' signer draft)
        -- 追記は成立済み。控えの失敗で同じ復旧をもう一度書かせない。
        missing <- liftIO case through' of
            ThisDevice -> pure []
            Recovering {} -> case Set.toList (completed after (\_ next -> position next) Set.\\ position r) of
                [top] ->
                    either (const [RecoveryChoiceUnconfirmed]) (const [])
                        <$> keepRecoveryChoice desk author' (refersTo top)
                _ -> pure [RecoveryChoiceUnconfirmed]
        liftIO (afterWriting desk at (noticed (warned <> missing) (openedBook after)))
    where
        succeeding = case through' of
            ThisDevice -> Nothing
            Recovering _ code next -> Just (code, next)


-- | 全端末の受領を確認した後、確かめた単一の先端にだけ、端末の署名で実体の抹消を記録する。
recordErasure
    :: Desk -> Store -> OpenLineage -> UTCTime -> NonEmpty ValueRef -> IO (Either Trouble OpenLineage)
recordErasure desk store lineage@(OpenLineage r _) now refs = runExceptT do
    (parent, device) <- case (Set.toList (position r), principalNamed r (DeviceName (deskPeer desk))) of
        ([top], Just principal) | Map.null (waiting r) -> pure (top, principal)
        _ -> throwError InConflict
    signer <- signerAt desk
    let
        uses = Map.singleton (whoIs device) (Set.fromList [Owl.DeviceOf (deskPeer desk), Owl.Write])
    aside <- planning (first Unspeakable (toRemark (Remark (SaidToBe "owl") now uses)))
    removal <- planning (first Unspeakable (toSpoken (Erasing refs)))
    after <- written (append r parent device signer (Definition.draft (removal :| []) aside))
    liftIO (afterWriting desk store (noticed (noticesOf lineage) (openedBook after)))


-- | 計画して、そのまま書く。
recordIn :: Desk -> Store -> OpenLineage -> Statement -> IO (Either Trouble OpenLineage)
recordIn desk at lineage statement =
    planIn desk lineage statement >>= either (pure . Left) \planned' ->
        recordPlanned desk at planned' (signerFor statement)


{- | 復旧コードで開く復旧の鍵。開くものがなければ 'Nothing'。

コードそのものも、開いた鍵も、画面やログに出さない。使い終えた鍵かどうかは、計画のときに
確かめる（'RecoverySpent'）。
-}
recoveryKeyFor :: Desk -> Store -> RecoveryCode -> IO (Either Trouble (Maybe RecoveryKey))
recoveryKeyFor desk at code = runExceptT do
    record <- maybe (throwError NoDeviceKey) pure (deskRecord desk)
    attached <- toList . attachedOnes <$> withExceptT NotAttached (ExceptT (attachedTo at))
    pure (listToMaybe (openedRecovery record code attached))


{- | 書いた後の始末。封筒を作り、まとめ、証言する。

記録はもう保存されているので、ここでの失敗は注意として返す。書けなかったと返すと、同じ取引をもう一度書かせてしまう。
-}
afterWriting :: Desk -> Store -> OpenLineage -> IO OpenLineage
afterWriting desk at written' = delivering desk at written' >>= tidied >>= attested desk


-- | 足りない封筒を作る。置けなければ、注意を付ける。
delivering :: Desk -> Store -> OpenLineage -> IO OpenLineage
delivering desk at lineage =
    either
        (const (noticed [EnvelopesUndelivered] lineage))
        (const (settledOf [EnvelopesUndelivered] lineage))
        <$> runExceptT (deliver desk at lineage)


{- | 増えた記録を、一つのファイルにまとめる（11-owl-interplay.md 11.10）。

まとめられなくても、書いた記録は残っている。目安に達したままなので、次に書いたときにもう一度まとめる。
-}
tidied :: OpenLineage -> IO OpenLineage
tidied lineage@(OpenLineage r _)
    | isPackDue r =
        either
            (\failure -> noticed [StorageNotice (PackingUnfinished failure)] lineage)
            (noticed (noticesOf lineage) . openedBook)
            <$> pack r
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
agreedOn (OpenLineage r _) = case current r of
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
        directories = case current r of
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
    (range, judged) <- case current r of
        Agreed _ state -> pure (wholeRange r, state)
        Conflicted conflict -> do
            (top, state) <- ownLine (deskPeer desk) r conflict
            pure (rangeFrom (Set.singleton top), state)
    withExceptT NotRead (ExceptT (chronicleOf (deskBook desk) range judged r))


{- | 先端ごとの系列を読む。競合の確認と解決のために、合わない系列もそれぞれ読む。
合っているときは、系列は一つだけである。
-}
readBranches :: Desk -> OpenLineage -> IO (Either Trouble [(CommitId, Chronicle)])
readBranches desk (OpenLineage r _) = runExceptT do
    branches <- case current r of
        Agreed _ state -> pure [(refersTo top, state) | top <- Set.toList (position r)]
        Conflicted conflict -> pure (Map.toList (branches conflict))
    traverse
        ( \(top, state) -> case locate r top of
            Nothing -> throwError InConflict
            Just ref ->
                (top,)
                    <$> withExceptT
                        NotRead
                        (ExceptT (chronicleOf (deskBook desk) (rangeFrom (Set.singleton ref)) state r))
        )
        branches


-- | この端末が書いた後に、書く前に読んだものへ続きを足す。足せなければ、読み直す（'followed'）。
readOn :: Desk -> Chronicle -> OpenLineage -> IO (Either Trouble Chronicle)
readOn desk earlier lineage@(OpenLineage r _) =
    followed (deskBook desk) earlier r >>= maybe (readBook desk lineage) (pure . first NotRead)
