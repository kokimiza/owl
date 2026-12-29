{- | 操作の列を OWL の Tx に直し、OWL の判定にかける。

パスキーの暗号の検証だけは済んだものとして渡す。ほかは、受け取った Tx と同じ道筋（祖先の登録簿での主体・承認・利用者の操作の検査）を通す。
-}
module Books
    ( Books (..)
    , Verdicts
    , noBooks
    , recordDeed
    , isUnited
    , verdicts
    , verdictsWithin
    , verdictsInTurn
    , admittedInRound
    , AdmissionRefusal (..)
    , AuthorRefusal (..)
    )
where

import Control.Monad (unless)
import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)
import Data.Either (fromRight, isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Word (Word64)
import Domain.Actor hiding (ActorCommand (..))
import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Actor.RecordedEvents
import Domain.Book.Admission
import Domain.Book.AuthoredTx
import Domain.Book.Authorization (authorizeRecord)
import Domain.Book.Merge (Merged (..), ResolutionStamp (..), mergeBranches, resolveBranches)
import Domain.Book.Merge.Identity (mergeEpoch, mergePeer)
import Domain.Book.Settings (BookEvent, BookInput (..), Entity (..), EntityKind (..), createBook)
import Domain.Book.State (BookState, bookActors, bookMembership, emptyBookState)
import Domain.Book.Transaction
import Domain.Book.TxHistory (TxHistory, replay)
import Domain.Event (DomainEvent (..))
import Domain.Label (LabelEvent (..), mkLabelName)
import Domain.Membership
    ( MemberExchangeKey
    , MemberSigningKey
    , MembershipEvent (..)
    , OrganizationRootKey
    , membershipDataKeyVersion
    , membershipEpoch
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    , ownerRecoveryMessage
    , verifyOwnerRecovery
    )
import Domain.Shared.Digest (TxDigest, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Domain.Shared.Money (Currency (JPY))
import Domain.Shared.Reason (Reason, mkReason)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID
import Domain.Actor qualified as Actor
import Domain.Shared.Actor qualified as Shared
import Steady.Ed25519 qualified as Ed

import Story


-- | 書いた Tx と、番号からの対応。
data Books = Books {
    written :: Map Int ReceivedTx
    , closure :: Map Int (Set Int)
    }


noBooks :: Books
noBooks = Books Map.empty Map.empty


idFor :: Word64 -> Int -> Id k
idFor kind n = Id (UUID.fromWords64 0x0196000000007000 (0x8000000000000000 + kind * 0x10000 + fromIntegral n))


given :: String -> Maybe a -> a
given what = fromMaybe (error ("fixture: " <> what))


why :: Reason
why = given "reason" (either (const Nothing) Just (mkReason "比較"))


rootSecret :: Ed.SecretKey
rootSecret = case Ed.secretKey (BS.replicate 32 3) of
    CryptoPassed secret -> secret
    CryptoFailed e -> error (show e)


rootKey :: OrganizationRootKey
rootKey = given "root key" (mkOrganizationRootKey (BA.convert (Ed.toPublic rootSecret)))


-- | 登録ごとに違う鍵。
signingKey :: Int -> MemberSigningKey
signingKey n = given "signing key" (mkMemberSigningKey (BS.replicate 32 (fromIntegral (n + 10))))


exchangeKey :: Int -> MemberExchangeKey
exchangeKey n = given "exchange key" (mkMemberExchangeKey (BS.replicate 32 (fromIntegral (n + 110))))


credential :: Key -> CredentialId
credential k = given "credential" (mkCredentialId (BS.pack [1, fromIntegral k]))


publicKey :: Key -> PasskeyPublicKey
publicKey k = given "public key" (mkPasskeyPublicKey (BS.cons 4 (BS.replicate 64 (fromIntegral k))))


evidenceOf :: Key -> PasskeyEvidence
evidenceOf k = PasskeyEvidence (credential k) "" "" ""


organizationOf :: OrganizationId
organizationOf = idFor 1 0


noon :: UTCTime
noon = UTCTime (fromGregorian 2027 3 1) 0


digestOf :: Id 'KTx -> TxDigest
digestOf = sha256Text . T.pack . show


-- | 祖先だけの Tx。
historyBefore :: Books -> Set Int -> TxHistory
historyBefore books ids =
    [ (authoredHeader tx, authoredEvents tx)
    | ReceivedTx {receivedAuthored = tx} <- Map.elems (Map.restrictKeys (written books) ids)
    ]


recordDeed :: Deed -> Books -> Books
recordDeed d books = Books (Map.insert (number d) tx (written books)) known
    where
        known =
            Map.insert
                (number d)
                (Set.insert (number d) (foldMap (\p -> Map.findWithDefault Set.empty p (closure books)) (after d)))
                (closure books)
        history = historyBefore books (before known d)
        state = fromRight emptyBookState (replay history)
        membership = bookMembership state
        parents = [authoredId (receivedAuthored p) | n <- after d, Just p <- [Map.lookup n (written books)]]
        digests =
            Map.fromList
                [ (i, digestOf i)
                | (h, _) <- history
                , let
                    i = txId h
                ]
        epoch = max (Epoch 1) (membershipEpoch membership)
        own = idFor 2 (number d)
        plain link =
            TxHeader
                (idFor 3 0)
                own
                link
                (Shared.User (claimOf (claim d)))
                (addUTCTime (fromIntegral (number d)) noon)
        resolved =
            [ mergedTx m
            | Keep n <- [act d]
            , Just kept <- [Map.lookup n (written books)]
            , Right m <-
                [ resolveBranches
                    (ResolutionStamp own (Shared.User (claimOf (claim d))) (addUTCTime (fromIntegral (number d)) noon))
                    (authoredId (receivedAuthored kept))
                    "比較"
                    history
                ]
            ]
        united = [mergedTx m | Unite <- [act d], p : _ <- [parents], Right m <- [mergeBranches p digests history]]
        header = case (united <> resolved, parents) of
            (h : _, _) -> h
            ([], []) -> plain Genesis
            ([], [p]) -> plain (Follows p)
            ([], p : ps) -> plain (Resolves (p :| ps) [] [] "比較")
        (writer, writtenAt)
            | null united = (idFor 4 (by d), epoch)
            | otherwise = (mergePeer, mergeEpoch)
        tx =
            ReceivedTx
                (AuthoredTx header (Set.fromList parents) writer writtenAt (eventsOf epoch state d))
                (digestOf (txId header))
                (Map.fromList [(p, digestOf p) | p <- parents])
                Set.empty


-- | 統合の規則が、この組の統合を許したか。
isUnited :: Books -> Int -> Bool
isUnited books n = case txLink . authoredHeader . receivedAuthored <$> Map.lookup n (written books) of
    Just (Merges _ _) -> True
    _ -> False


claimOf :: Claim -> ActorClaim
claimOf = \case
    Nameless -> Declared "somebody"
    Named p -> Registered (idFor 5 p)
    InSession p s -> SignedIn (idFor 5 p) (idFor 6 s)
    ApprovedWith p k -> Approved (idFor 5 p) (evidenceOf k)


eventsOf :: Epoch -> BookState -> Deed -> [DomainEvent]
eventsOf epoch state d = case act d of
    Found ->
        [ BookEvent created
        , MembershipEvent
            (OrganizationCreated organizationOf rootKey (idFor 4 0) (signingKey 0) (exchangeKey 0))
        ]
    Enter ->
        [ LabelEvent
            (LabelAttached (given "label" (either (const Nothing) Just (mkLabelName "x"))) (idFor 7 (number d)))
        ]
    AddDevice device role ->
        [ MembershipEvent
            ( PeerAdded
                (idFor 8 (number d))
                (idFor 4 device)
                (signingKey (number d))
                (exchangeKey (number d))
                role
            )
        ]
    ChangeRole device role -> [MembershipEvent (PeerRoleChanged (idFor 4 device) role)]
    RevokeDevice device ->
        [ MembershipEvent (PeerRevoked (idFor 4 device) why Nothing)
        , MembershipEvent (DataKeyRotated (membershipDataKeyVersion membership + 1))
        ]
    Recover device reset ->
        MembershipEvent
            ( OwnerRecovered
                (idFor 4 device)
                (signingKey (number d))
                (exchangeKey (number d))
                rootKey
                (signature device)
            )
            : foldMap (\(p, k) -> [ActorEvent (ActorCredentialsReset (idFor 5 p) (stopped p)), added p k]) reset
    Register p role -> [ActorEvent (ActorRegistered (idFor 5 p) "person" role)]
    ChangePersonRole p role -> [ActorEvent (ActorRoleChanged (idFor 5 p) role)]
    Retire p -> [ActorEvent (ActorRetired (idFor 5 p) why)]
    AddKey p k -> [added p k]
    RevokeKey p k -> [ActorEvent (CredentialRevoked (idFor 5 p) (credential k) why)]
    SetPolicy policy -> [ActorEvent (ApprovalPolicyChanged policy)]
    SignIn p k s ->
        [ ActorEvent
            ( ActorSignedIn
                ( SessionStart
                    ( SessionTerms
                        (idFor 6 s)
                        (idFor 5 p)
                        (idFor 3 0)
                        (idFor 4 (by d))
                        (addUTCTime (fromIntegral (number d)) noon)
                        (addUTCTime 36000 noon)
                        epoch
                    )
                    (evidenceOf k)
                )
            )
        ]
    SignOut s -> [ActorEvent (ActorSignedOut (idFor 6 s))]
    Unite -> []
    Keep _ -> []
    where
        membership = bookMembership state
        created :: BookEvent
        created =
            fromRight
                (error "book")
                (createBook (idFor 3 0) (BookInput "comparison" (Entity "comparison" Corporation) JPY "Asia/Tokyo"))
        -- 復旧が止めるのは、まだ止めていないパスキーのすべて
        stopped p =
            [ credentialId c
            | Just actor <- [findActor (idFor 5 p) =<< bookActors state]
            , c <- findCredentials actor
            , null (credentialRevocation c)
            ]
        added p k = ActorEvent (CredentialAdded (idFor 5 p) (NewCredential (credential k) (publicKey k) "key"))
        signature :: Device -> ByteString
        signature device =
            BA.convert
                ( Ed.sign
                    rootSecret
                    (Ed.toPublic rootSecret)
                    ( ownerRecoveryMessage
                        organizationOf
                        (membershipEpoch membership)
                        (idFor 4 device)
                        (signingKey (number d))
                        (exchangeKey (number d))
                    )
                )


{- | 受け取った側の本人確認（@Infrastructure.ActorValidation@）から、暗号の検証を除いたもの。パスキーの証拠は、
その鍵で正しく作られたものとして扱う。
-}
checkSubject :: BookState -> AuthoredTx -> Either ActorRefusal ()
checkSubject ancestor tx = case (txLink header, bookActors ancestor) of
    (Merges _ _, _) -> Right ()
    (_, Nothing) -> Right ()
    (_, Just registry) -> do
        approval <- case txActor header of
            Shared.User (Approved actor evidence) ->
                either
                    (const (Left InvalidApproval))
                    (Right . Just)
                    ( verifyApproval
                        registry
                        epoch
                        (sha256Text "approval")
                        actor
                        (assertion (sha256Text "approval") evidence)
                    )
            _ -> Right Nothing
        case txActor header of
            Shared.User who -> do
                refusing
                    (verifyClaim registry (ClaimContext epoch (authoredBy tx) (txRecordedAt header)) who approval)
                case who of
                    SignedIn actor session ->
                        unless
                            ( isRight
                                ( maybe
                                    (Left ())
                                    Right
                                    (sessionCredential registry actor . sessionEvidence . sessionStart =<< findSession session registry)
                                )
                            )
                            (Left InvalidSession)
                    _ -> Right ()
            _ -> Right ()
        steps <- maybe (Left (ActorRejected [])) Right (recordedSteps events)
        commands <- traverse command steps
        replayCommands (context approval) registry commands events
        refusing (authorizeRecord registry epoch (txLink header) (authoredEvents tx) approval)
    where
        header = authoredHeader tx
        epoch = authoredEpoch tx
        events = [e | ActorEvent e <- authoredEvents tx]
        refusing = either (Left . toActorRefusal) Right
        assertion digest evidence = PasskeyAssertion organizationOf (keyFor evidence) digest True evidence
        keyFor evidence = given "key" (Map.lookup (evidenceCredential evidence) keys)
        keys = Map.fromList [(credential k, publicKey k) | k <- [0 .. 99]]
        command = \case
            Commanded c -> Right c
            StartedSession start ->
                Right
                    ( Actor.SignIn
                        (sessionTerms start)
                        (assertion (sessionDigest organizationOf (sessionTerms start)) (sessionEvidence start))
                    )
        context approval =
            ActorContext {
                ctxBook = txBook header
                , ctxPeer = authoredBy tx
                , ctxEpoch = epoch
                , ctxRecordedAt = txRecordedAt header
                , ctxApproval = approval
                , ctxRootSigned =
                    or
                        [ verifyOwnerRecovery (bookMembership ancestor) peer signing exchange root proof
                        | MembershipEvent (OwnerRecovered peer signing exchange root proof) <- authoredEvents tx
                        ]
                , ctxProofDigest = sha256Text "proof"
                , ctxProofs =
                    [ assertion (sha256Text "proof") (PasskeyEvidence (newCredentialId new) "" "" "")
                    | CredentialAdded _ new <- events
                    ]
                , ctxDraft = False
                }


type Verdicts = Map Int (Either AdmissionRefusal Admission)


-- | すべてを受け取り、待っているものを、増えなくなるまで判断し直したときの判定。
verdicts :: Books -> Verdicts
verdicts books = verdictsInTurn books (Map.keys (written books) : replicate (Map.size (written books)) [])


-- | その記録と祖先だけを受け取ったときの判定。
verdictsWithin :: Books -> Int -> Verdicts
verdictsWithin books n = verdictsInTurn books [Set.toList (Map.findWithDefault Set.empty n (closure books))]


-- | 受け入れたのが、判断し直しの何度目か。一度受け入れたものは戻らないので、後から受け入れた失効は、先のものに効かない。
admittedInRound :: Books -> Map Int Int
admittedInRound books =
    Map.fromListWith
        min
        [ (n, turn)
        | turn <- [1 .. Map.size (written books)]
        , (n, Right _) <-
            Map.toList (verdictsInTurn books (Map.keys (written books) : replicate (turn - 1) []))
        ]


-- | まとまりごとに受け取り、待っているものを毎回判断し直したときの、最後の判定。一度受け入れたものは戻らない。
verdictsInTurn :: Books -> [[Int]] -> Verdicts
verdictsInTurn books = go Map.empty Map.empty Set.empty
    where
        go _ final _ [] = final
        go canonical final waiting (batch : rest) = go canonical' final' waiting' rest
            where
                candidates = Map.restrictKeys (written books) (Set.union waiting (Set.fromList batch))
                judged =
                    Map.fromList
                        [ (n, verdict)
                        | ((n, _), _, verdict) <-
                            admitReceived
                                (\ancestor (_, tx) -> checkSubject ancestor (receivedAuthored tx))
                                canonical
                                [((n, tx), tx) | (n, tx) <- Map.toList candidates]
                        ]
                accepted = Map.filter isRight judged
                canonical' =
                    Map.union
                        canonical
                        ( Map.fromList
                            [(authoredId (receivedAuthored tx), tx) | tx <- Map.elems (Map.intersection candidates accepted)]
                        )
                final' = Map.union judged final
                waiting' = Map.keysSet (Map.difference judged accepted)
