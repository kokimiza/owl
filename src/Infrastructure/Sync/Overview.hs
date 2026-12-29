{- | 同期の件数の組み立て（@owl sync status@、FR-SYN-009、設計書 9.11）。

Quarantine・競合・他の端末の Manifest から 'SyncCounts' を作る。帳簿を読めなくても
Quarantine の件数だけは示せるよう、部分的に分かったものはそのまま返し、
分からないものは 'Nothing' にする（零や「問題なし」にしない）。
-}
module Infrastructure.Sync.Overview
    ( syncCounts
    , quarantineWaiting
    , RevocationReview (..)
    , revocationReview
    , unadoptedRelated
    , devicesUsedBy
    )
where

import Control.Exception (IOException, try)
import Data.List.NonEmpty (toList)
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Eyrie
    ( Principal (..)
    , Reading (..)
    , WitnessSummary (..)
    , calculated
    , contested
    , equivocal
    , heardWitnesses
    , position
    , reading
    , refersTo
    , summary
    , waiting
    )
import System.Directory (doesDirectoryExist, getModificationTime, listDirectory)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId)
import Domain.Actor.Registry.State (ActorEvent (..))
import Domain.Authority.Recorded (Name (DeviceName))
import Domain.Book (bookMembership)
import Domain.Book.Merge (ConflictReport (..))
import Domain.Book.Transaction (TxHeader (..))
import Domain.Book.TxHistory (ancestorsOf)
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( PeerId
    , findAllMembers
    , memberPeer
    , memberRevokedAt
    , membershipOrganization
    )
import Domain.Membership.Event (MembershipEvent (..))
import Domain.Shared.Actor (claimedActor, declaredUser)
import Domain.Shared.Id (Id (..), Kind (KTx), parseId)
import Domain.Shared.IdResolution (ResolutionResult (..), resolveId)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Attesting (principalNamed)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Recording (OpenLineage (..))
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.OpenBook.Session.Lineage (lineageIn, recordFolder)
import Infrastructure.Store.Manifest (Manifest (..), loadManifest, manifestPath)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), loadBook)
import Infrastructure.Sync.Store
    ( Quarantined (..)
    , isWaiting
    , listQuarantine
    , oversizedObjects
    , syncConflicts
    )
import Query.SyncView (ManifestSummary (..), SyncCounts (..), estimateUnsynced)


-- | 到着や検証を待っている件数。
quarantineWaiting :: [Quarantined] -> Int
quarantineWaiting = length . filter isWaiting


{- | この端末（@peer@）から見た帳簿（@root@）の同期の件数。

最後の活動は、Quarantine に入った時刻と、他の現役端末の Manifest をこの端末に
書いた時刻のうち最も新しいもの。どちらも「受け取ってここに残っている」記録で、
同期が完了したことや、相手が今もその状態であることの証明ではない。
-}
syncCounts :: KeyStore -> FilePath -> UUID -> IO SyncCounts
syncCounts keys root peer = do
    recorded <- doesDirectoryExist (recordFolder root)
    if recorded
        then recordedCounts keys root peer
        else storedCounts keys root peer


storedCounts :: KeyStore -> FilePath -> UUID -> IO SyncCounts
storedCounts keys root peer = do
    quarantined <- listQuarantine root
    conflicts <- syncConflicts keys root peer
    opened <- openBook keys peer (declaredUser "owner") root
    (unsynced, atLeast, manifestTimes) <- case opened of
        Left _ -> pure (Nothing, 0, [])
        Right session -> case openedRepository session of
            Nothing -> pure (Nothing, 0, [])
            Just book -> do
                let
                    membership = bookMembership (openedState session)
                    others =
                        [ memberPeer member
                        | member <- findAllMembers membership
                        , isNothing (memberRevokedAt member)
                        , memberPeer member /= Id peer
                        ]
                summaries <- traverse (summaryOf book) others
                times <- traverse (manifestTime . unId) others
                let
                    (exact, lower) =
                        estimateUnsynced
                            (Map.size (openedHistory session))
                            (Map.keys (openedHistory session))
                            (isJust (membershipOrganization membership))
                            summaries
                pure (exact, lower, catMaybes times)
    oversized <- Set.fromList <$> oversizedObjects root
    tooLarge <-
        if Set.null oversized
            then pure (Just [])
            else
                either
                    (const Nothing)
                    (\stored -> Just [tx | (tx, s) <- Map.toList (storedTxs stored), stxObject s `Set.member` oversized])
                    <$> loadBook keys root peer
    let
        (conflict, tips) = case conflicts of
            Left _ -> (Nothing, 0)
            Right Nothing -> (Just False, 0)
            Right (Just (report, _)) ->
                (Just (not (null (conflictKinds report))), length (toList (conflictTips report)))
        activity =
            maximumMaybe
                (mapMaybe quarantinedAt quarantined <> manifestTimes)
    pure
        SyncCounts {
            countsLastActivityAt = activity
            , countsUnsynced = unsynced
            , countsUnsyncedAtLeast = atLeast
            , countsQuarantineWaiting = quarantineWaiting quarantined
            , countsQuarantineTotal = length quarantined
            , countsConflict = conflict
            , countsConflictTips = tips
            , countsTooLarge = tooLarge
            }
    where
        unId (Id u) = u
        summaryOf book (Id other) =
            loadManifest keys root book peer other >>= \case
                Right (Just (manifest, _)) ->
                    pure
                        ( Just
                            ( ManifestSummary
                                (Map.keys (manifestTips manifest))
                                (manifestTxCount manifest)
                            )
                        )
                _ -> pure Nothing
        manifestTime :: UUID -> IO (Maybe UTCTime)
        manifestTime other =
            either (const Nothing) Just
                <$> try @IOException (getModificationTime (manifestPath root other))
        maximumMaybe :: [UTCTime] -> Maybe UTCTime
        maximumMaybe = \case
            [] -> Nothing
            times -> Just (maximum times)


{- | 記録のある帳簿の同期の件数。

未同期は、ほかの端末の証言から見積もる。証言がない端末については分からないものとし、
零とは言わない。競合は先端の組から、待っているものは受け取ったが確かめられない記録から数える。
最後の活動は、証言のファイルをこの端末に書いた時刻のうち最も新しいもの。
-}
recordedCounts :: KeyStore -> FilePath -> UUID -> IO SyncCounts
recordedCounts keys root peer = do
    opened <- lineageIn keys peer root False
    case opened of
        Right (Just ((OpenLineage r _), chronicle, _)) -> do
            witnesses <- heardWitnesses r
            activity <- witnessActivity root
            let
                state = chronicled chronicle
                membership = bookMembership state
                others =
                    [ memberPeer member
                    | member <- findAllMembers membership
                    , isNothing (memberRevokedAt member)
                    , memberPeer member /= Id peer
                    ]
                localIds = map txOf (Set.toList (summary r))
                summaries = case witnesses of
                    Left _ -> map (const Nothing) others
                    Right heard ->
                        [summaryFor heard other | other <- others]
                summaryFor heard other =
                    case [ summary'
                         | (principal, summary') <- Map.toList heard
                         , principalNamed r (DeviceName other) == Just principal
                         ] of
                        summary' : _
                            | testifiedHeads summary' == Set.map refersTo (position r) ->
                                Just (ManifestSummary localIds (Set.size (summary r)))
                            | otherwise ->
                                Just
                                    ( ManifestSummary
                                        (map txOf (Set.toList (testifiedHeads summary')))
                                        (testifiedCount summary')
                                    )
                        [] -> Nothing
                (exact, lower) =
                    estimateUnsynced
                        (Set.size (summary r))
                        localIds
                        (isJust (membershipOrganization membership))
                        summaries
                headsCount = Set.size (position r)
                conflicted = case reading (calculated r) of
                    Conflicted _ -> True
                    Agreed _ _ -> False
                waitingCount = Map.size (waiting r)
                equivocalCount = Map.size (equivocal r)
            pure
                SyncCounts {
                    countsLastActivityAt = activity
                    , countsUnsynced = exact
                    , countsUnsyncedAtLeast = lower
                    , countsQuarantineWaiting = waitingCount
                    , countsQuarantineTotal = waitingCount + equivocalCount
                    , countsConflict = Just conflicted
                    , countsConflictTips = if headsCount > 1 then headsCount else 0
                    , countsTooLarge = Just []
                    }
        _ ->
            pure
                SyncCounts {
                    countsLastActivityAt = Nothing
                    , countsUnsynced = Nothing
                    , countsUnsyncedAtLeast = 0
                    , countsQuarantineWaiting = 0
                    , countsQuarantineTotal = 0
                    , countsConflict = Nothing
                    , countsConflictTips = 0
                    , countsTooLarge = Nothing
                    }


-- | 証言のファイルを書いた時刻のうち、最も新しいもの。
witnessActivity :: FilePath -> IO (Maybe UTCTime)
witnessActivity root = do
    let
        dir = recordFolder root </> "witnesses"
    present <- doesDirectoryExist dir
    if not present
        then pure Nothing
        else do
            entries <- listDirectory dir
            times <-
                traverse
                    ( \entry ->
                        either (const Nothing) Just
                            <$> try @IOException (getModificationTime (dir </> entry))
                    )
                    entries
            pure case catMaybes times of
                [] -> Nothing
                found -> Just (maximum found)


{- | 失効した端末の見直しの一覧（FR-EYR-133）。

盗まれた時刻は履歴から分からない。最後に信頼できる時点（記録の ID）を指定すれば、
その記録とその祖先は見直しから外し、それ以外にその端末が書いた記録と、
その端末が登録した端末・利用者を並べる。指定しなければ、すべて並べる。
記録した時刻は書いた者の申告なので、絞り込みには使わない。
指定がなければ、失効の記録に残した信頼できる時点（FR-EYR-133）を使う。
採用されていない主体（競合する使用）は、その端末が登録したものと、
その端末が使ったものだけを一覧で示す。ほかの端末の競合は混ぜない。
-}
data RevocationReview = RevocationReview {
    reviewRecords :: [(Id 'KTx, UTCTime)]
    , reviewDevices :: [UUID]
    , reviewUsers :: [Text]
    , reviewUnadopted :: [(Id 'KTx, Int, [Id 'KTx])]
    -- ^ 採用されていない主体（登録した記録・その番号・競合する使用の記録）
    , reviewTrusted :: Maybe (Id 'KTx)
    }
    deriving stock (Eq, Show)


{- | 見直しの一覧を作る。信頼できる時点の指定がこの帳簿の記録に当たらなければ、
その指定を返して断る。失効の前に確かめられるよう、失効していなくても呼べる。
-}
revocationReview
    :: KeyStore -> FilePath -> UUID -> UUID -> Maybe Text -> IO (Either Text RevocationReview)
revocationReview keys root peer revoked trusted =
    lineageIn keys peer root False >>= \case
        Right (Just (OpenLineage r _, chronicle, _)) ->
            pure case trustedPoint chronicle of
                Left given -> Left given
                Right point ->
                    let
                        trustedAncestors =
                            maybe Set.empty (ancestorsOf (transcript chronicle)) point
                        mine =
                            [ (header, events)
                            | (header, events) <- transcript chronicle
                            , Map.lookup (txId header) (writtenBy chronicle)
                                == Just (Id revoked)
                            , txId header `Set.notMember` trustedAncestors
                            ]
                        written =
                            Set.fromList
                                [ txId header
                                | (header, _) <- transcript chronicle
                                , Map.lookup (txId header) (writtenBy chronicle)
                                    == Just (Id revoked)
                                ]
                        -- 復旧の記録は復旧の主体が書くので、書いた端末では辿れない。
                        -- 復旧で登録された端末との関係で拾う
                        recovered =
                            Set.fromList
                                [ txId header
                                | (header, events) <- transcript chronicle
                                , MembershipEvent (OwnerRecovered (Id gone) _ _ _ _) <- events
                                , gone == revoked
                                ]
                        unadopted =
                            unadoptedRelated
                                written
                                recovered
                                [ ( txOf (enrolledIn principal)
                                  , enrolledAt principal
                                  , map txOf (Set.toList usedIn)
                                  )
                                | (principal, usedIn) <- Map.toList (contested (calculated r))
                                ]
                    in
                        Right
                            RevocationReview {
                                reviewRecords =
                                    [(txId header, txRecordedAt header) | (header, _) <- mine]
                                , reviewDevices =
                                    [ unId added
                                    | (_, events) <- mine
                                    , MembershipEvent (PeerAdded _ added _ _ _) <- events
                                    ]
                                , reviewUsers =
                                    [ name
                                    | (_, events) <- mine
                                    , ActorEvent (ActorRegistered _ name _) <- events
                                    ]
                                , reviewUnadopted = unadopted
                                , reviewTrusted = point
                                }
        _ -> pure case trusted of
            Just given -> Left given
            Nothing -> Right (RevocationReview [] [] [] [] Nothing)
    where
        unId (Id u) = u
        trustedPoint chronicle = case trusted of
            Nothing ->
                Right
                    ( case [ point
                           | (_, events) <- transcript chronicle
                           , MembershipEvent (PeerRevoked (Id gone) _ point) <- events
                           , gone == revoked
                           ] of
                        points -> foldl' (\_ point -> point) Nothing points
                    )
            Just given ->
                let
                    known = map (txId . fst) (transcript chronicle)
                in
                    case parseId given of
                        Just point
                            | point `elem` known -> Right (Just point)
                        _ -> case resolveId given known of
                            Resolved point -> Right (Just point)
                            _ -> Left given


{- | その利用者として書いた記録のある、まだ失効していない端末。

利用者を引退させても端末の登録は残るので、引退のときに警告として並べる。
端末と利用者の結び付きは登録にはないため、記録の主体から辿る。
その利用者として一度も書いていない端末は、ここには出ない。
-}
devicesUsedBy :: KeyStore -> FilePath -> UUID -> ActorId -> IO [PeerId]
devicesUsedBy keys root peer actor =
    lineageIn keys peer root False >>= \case
        Right (Just (_, chronicle, _)) ->
            pure [device | device <- Set.toAscList used, device `Set.member` active]
            where
                used =
                    Set.fromList
                        [ device
                        | (header, _) <- transcript chronicle
                        , claimedActor (txActor header) == Just actor
                        , Just device <- [Map.lookup (txId header) (writtenBy chronicle)]
                        ]
                active =
                    Set.fromList
                        [ memberPeer member
                        | member <- findAllMembers (bookMembership (chronicled chronicle))
                        , isNothing (memberRevokedAt member)
                        ]
        _ -> pure []


{- | 採用されていない主体のうち、対象の端末に関係するものだけ（FR-EYR-133）。

関係するのは、その端末が登録したもの（登録した記録をその端末が書いた）と、
その端末が使ったもの（競合する使用の記録をその端末が書いたか、その使用で
その端末が復旧により登録された）である。ほかの端末の競合は混ぜない。
-}
unadoptedRelated
    :: Set.Set (Id 'KTx)
    -> Set.Set (Id 'KTx)
    -> [(Id 'KTx, Int, [Id 'KTx])]
    -> [(Id 'KTx, Int, [Id 'KTx])]
unadoptedRelated written recovered =
    filter
        ( \(enrolled, _, uses) ->
            enrolled `Set.member` written
                || any (`Set.member` written) uses
                || any (`Set.member` recovered) uses
        )
