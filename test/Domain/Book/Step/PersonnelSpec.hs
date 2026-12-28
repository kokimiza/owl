-- | 届いた、端末と利用者の記録（eyrie の設計書 8.4・8.11）。
module Domain.Book.Step.PersonnelSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Clock (addUTCTime)
import Test.Hspec

import Domain.Actor.Approval (Operation (..))
import Domain.Actor.Registry
    ( ActorError (..)
    , ActorEvent (..)
    , ApprovalPolicy (..)
    , InvitationFlaw (..)
    , PasskeyEvidence (..)
    , SessionFlaw (..)
    , SessionStart (..)
    , SessionTerms (..)
    )
import Domain.Authority
import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.Membership (MemberRole (..), MembershipError (..), MembershipEvent (..))
import Domain.Shared.Epoch (genesisEpoch)
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Personnel
import Support.Stepping hiding (Record, put)

import Domain.Actor.Registry qualified as Person
import Domain.Membership qualified as Membership


spec :: Spec
spec = describe "step for devices and people" do
    created <- runIO bookCreated
    let
        genesis = maybe [] (pure . BookEvent . BookCreated) (bookIdentity created)
        first' =
            written
                []
                0
                []
                []
                (genesis <> [MembershipEvent (OrganizationCreated (mkId 90) rootKey phone (signing 1) (exchange 1))])
        rootKey = assured (Membership.mkOrganizationRootKey (bytes 9))
        next above n = written above n [0 .. n - 1]
        -- 0 根、1 端末の招待、2 復旧コードで alice と bob、3 端末の追加
        history =
            foldl'
                (\above (n, who, events) -> above <> [next above n who events])
                [first']
                [ (device, [thePhone], [invite 50, invite 51])
                ,
                    ( person
                    , [code]
                    ,
                        [ ActorEvent (ActorRegistered alice "alice" Person.Owner)
                        , addKey alice "alice"
                        , ActorEvent (ActorRegistered bob "bob" Person.Member)
                        , addKey bob "bob"
                        ]
                    )
                , (3, approved, [adding 50 laptop 2 Bookkeeper])
                ]
        begun = putAll history nothingJudged history
        known = [0 .. 3]
        after' = written history
        onward = after' 10 known
        try r = do
            judged <- either (fail . show) pure begun
            pure (() <$ put history judged r)
        together x y = do
            judged <- either (fail . show) pure begun
            let
                orders = [putAll history judged [x, y], putAll history judged [y, x]]
            [either (Left . show) (const (Right ())) o | o <- orders] `shouldBe` [Right (), Right ()]
            case orders of
                [a, b] -> a `shouldBe` b
                _ -> pure ()
        renaming = decided nothingJudged {judgedBook = created} [ChangeBookSetting (RenameBook "甲") why]

    it "根・招待・登録・端末の追加を、順に受け入れる" $
        fmap (const ()) begun `shouldBe` Right ()

    it "MB1 組織は、最初の記録でだけ作れる" $
        try
            ( onward
                approved
                [MembershipEvent (OrganizationCreated (mkId 91) rootKey phone (signing 1) (exchange 1))]
            )
            `shouldReturn` Left (NotAllowed [BookMembershipError OrganizationAlreadyCreated])

    describe "書いた者の権限" do
        it "記帳には、書く権限が要る。閲覧だけの端末は書けない" do
            let
                viewing = [(Enrolled 3 0, Device laptop Viewer)]
            try (onward [theLaptop] renaming) `shouldReturn` Right ()
            try (onward viewing renaming) `shouldReturn` Left (LacksPermission Write)
            try (onward [] renaming) `shouldReturn` Left (LacksPermission Write)

        it "付いている操作が、イベントに要るものと違えば断る" do
            let
                smuggled = Enrolling (permissionsOf (Device (mkId 9) Owner)) Nothing SignsWhenUsed
                r = onward approved renaming
                revoking = onward approved [MembershipEvent (PeerRevoked laptop why), rotated]
            try r {carries = [smuggled]} `shouldReturn` Left CarriesOtherChanges
            -- AU12 登録されるパスキーの署名を求めない形に、付け替えられない
            let
                adding' = onward approved [addKey bob "二つ目"]
                unproven = \case
                    Enrolling permissions old SignsFromEnrolment -> Enrolling permissions old SignsWhenUsed
                    change -> change
            try adding' `shouldReturn` Right ()
            try adding' {carries = map unproven (carries adding')} `shouldReturn` Left CarriesOtherChanges
            try revoking `shouldReturn` Right ()
            try revoking {carries = []} `shouldReturn` Left CarriesOtherChanges

        it "本人だと確かめられない利用者の権限を使えば断る" $
            try (onward [thePhone, asAlice] renaming) `shouldReturn` Left Impersonates

        it "AU5 承認が必須なら、方針の採用には利用者の承認が要る。端末の招待には Owner の承認が要る" do
            let
                required = onward approved [ActorEvent (ApprovalPolicyChanged ApprovalRequired)]
                strict = history <> [required]
                later who events = do
                    judged <- either (fail . show) pure (begun >>= \j -> put strict j required)
                    pure (() <$ put strict judged (written strict 11 (10 : known) who events))
                adopting = decided (unwrap begun) [adoptFrom (day 2027 7 1)]
                asking = NeedsApproval
            later [thePhone] renaming `shouldReturn` Right ()
            later [thePhone] adopting `shouldReturn` Left (asking AccountingPolicyChange)
            later [theLaptop, asBob, bobSigns] adopting `shouldReturn` Right ()
            later [thePhone] [invite 60] `shouldReturn` Left (asking PeerAdministration)
            later [thePhone, asBob, bobSigns] [invite 60] `shouldReturn` Left (asking PeerAdministration)
            later approved [invite 60] `shouldReturn` Right ()

    describe "並行した変更は、どちらの順でも同じになる" do
        let
            x says = after' 10 known approved says
            y says = after' 11 known approved says
            revoking d because = [MembershipEvent (PeerRevoked d because), rotated]
        for_
            [ ("別々の端末の招待", [invite 60], [invite 61])
            , ("同じ招待での、二つの端末の追加", [adding 51 (mkId 3) 3 Viewer], [adding 51 (mkId 4) 4 Viewer])
            , ("同じ端末の、二度の追加", [adding 51 (mkId 3) 3 Viewer], [adding 51 (mkId 3) 4 Owner])
            ,
                ( "同じ端末の、違う役割への変更"
                , [MembershipEvent (PeerRoleChanged laptop Viewer)]
                , [MembershipEvent (PeerRoleChanged laptop Owner)]
                )
            , ("違う理由での失効", revoking laptop why, revoking laptop (reason "紛失"))
            , ("互いの失効", revoking laptop why, revoking phone why)
            ,
                ( "同じ利用者の、違う理由での停止"
                , [ActorEvent (ActorRetired bob why)]
                , [ActorEvent (ActorRetired bob (reason "退任"))]
                )
            ,
                ( "同じ利用者の、違う役割への変更"
                , [ActorEvent (ActorRoleChanged bob Person.Owner)]
                , [ActorEvent (ActorRetired bob why)]
                )
            , ("端末の変更と記帳", revoking laptop why, renaming)
            ]
            \(what, a, b) -> it what (together (x a) (y b))

        it "AU9 一度きりの招待が、二つの端末で使われた" do
            let
                inviting = after' 10 known approved [welcoming 70 bob]
                open = history <> [inviting]
                invited = (Enrolled 10 0, Invitation bob (mkId 70))
                uses n name = written open n (10 : known) [invited] (joining 70 bob name)
                orders = [[uses 11 "a", uses 12 "b"], [uses 12 "b", uses 11 "a"]]
                reached = [begun >>= \j -> putAll open j (inviting : o) | o <- orders]
            [either (Left . show) (const (Right ())) r | r <- reached] `shouldBe` [Right (), Right ()]
            case reached of
                [a, b] -> a `shouldBe` b
                _ -> pure ()

    describe "端末" do
        let
            device' = NotAllowed . pure . BookMembershipError
            tryAll cases = for_ cases \(who, events, expected) -> try (onward who events) `shouldReturn` expected
        it "招待は、管理する端末が、24時間までの期限で出す" $
            tryAll
                [ ([theLaptop], [invite 60], Left (LacksPermission Manage))
                , ([thePhone], [invite 50], Left (device' (DuplicateInviteId (mkId 50))))
                , ([thePhone], [inviteUntil 60 checkedNow], Left (device' (InviteExpiryInvalid (mkId 60))))
                ,
                    ( [thePhone]
                    , [inviteUntil 60 (addUTCTime 86401 checkedNow)]
                    , Left (device' (InviteExpiryInvalid (mkId 60)))
                    )
                , ([thePhone], [inviteUntil 60 (addUTCTime 86400 checkedNow)], Right ())
                ]
        it "MB3 端末の追加には、使える招待と、新しい鍵が要る" $
            tryAll
                [ (approved, [adding 51 (mkId 3) 3 Viewer], Right ())
                , (approved, [adding 52 (mkId 3) 3 Viewer], Left (device' (InviteNotFound (mkId 52))))
                , (approved, [adding 50 (mkId 3) 3 Viewer], Left (device' (InviteAlreadyUsed (mkId 50))))
                , (approved, [adding 51 laptop 3 Viewer], Left (device' (PeerAlreadyRegistered laptop)))
                , (approved, [adding 51 (mkId 3) 2 Viewer], Left (device' (PeerKeyReused (mkId 3))))
                ,
                    ( approved
                    , replicate 5 (MembershipEvent (PeerInvitationFailed (mkId 51))) <> [adding 51 (mkId 3) 3 Viewer]
                    , Left (device' (InviteInvalidatedError (mkId 51)))
                    )
                ]
        it "期限を過ぎた招待では、追加できない" do
            let
                late = writtenAt' (addUTCTime 3600 checkedNow) history 10 known approved [adding 51 (mkId 3) 3 Viewer]
            try late `shouldReturn` Left (device' (InviteExpired (mkId 51)))
        it "失効と復旧には、新しい鍵が要る。鍵の版は一つずつ進める" $
            tryAll
                [ (approved, [MembershipEvent (PeerRevoked laptop why)], Left KeepsOldKey)
                ,
                    ( approved
                    , [MembershipEvent (PeerRevoked laptop why), MembershipEvent (DataKeyRotated 3)]
                    , Left (device' (DataKeyVersionInvalid 3))
                    )
                , (approved, [rotated, MembershipEvent (DataKeyRotated 3)], Right ())
                ]
        it "FR-MEM-003 復旧と書けるのは、復旧の鍵を使った記録だけ" do
            let
                recovering = MembershipEvent (OwnerRecovered (mkId 3) (signing 3) (exchange 3) "")
                successor = (Enrolled person 0, RecoveryKey)
            tryAll
                [ ([successor], [recovering, rotated], Right ())
                , ([successor], [recovering], Left KeepsOldKey)
                , (approved, [recovering, rotated], Left (LacksPermission Recovery))
                ]
        it "FR-EYR-115 名簿に載らない、外した分岐で登録された端末も、失効させられる" do
            let
                dropped = after' 9 known approved [adding 51 (mkId 3) 3 Owner]
                both = history <> [dropped]
                revoking = written both 10 (9 : known) approved [MembershipEvent (PeerRevoked (mkId 3) why), rotated]
            judged <- either (fail . show) pure begun
            carries revoking `shouldBe` [Revoking (Enrolled 9 0), HandingKey]
            fmap (const ()) (put both judged revoking) `shouldBe` Right ()

    describe "利用者" do
        let
            person' = NotAllowed . pure . BookActorError
            tryAll cases = for_ cases \(who, events, expected) -> try (onward who events) `shouldReturn` expected
        it "登録していない利用者に、パスキーだけを足せない" $
            tryAll
                [ (approved, [addKey (mkId 13) "carol"], Left (person' (UnknownActor (mkId 13))))
                ,
                    ( approved
                    , [ActorEvent (ActorRegistered (mkId 13) "carol" Person.Member), addKey (mkId 13) "carol"]
                    , Right ()
                    )
                , (approved, [welcoming 70 (mkId 13)], Left (person' (UnknownActor (mkId 13))))
                ,
                    ( approved
                    , [ActorEvent (ActorRegistered (mkId 13) " " Person.Member)]
                    , Left (person' EmptyActorName)
                    )
                ]
        it "停止するパスキーは、その人のものでなければならない" $
            tryAll
                [ (approved, [ActorEvent (CredentialRevoked bob bobKey why)], Right ())
                ,
                    ( approved
                    , [ActorEvent (CredentialRevoked alice bobKey why)]
                    , Left (person' (UnknownCredential bobKey))
                    )
                ]
        it "AU7 作り直しは、復旧の鍵で、有効なパスキーをすべて止めて、一つだけ足す" do
            let
                successor = [(Enrolled person 0, RecoveryKey)]
                reset cs = ActorEvent (ActorCredentialsReset alice cs)
            tryAll
                [ (successor, [reset [aliceKey], addKey alice "new"], Right ())
                , (successor, [reset [], addKey alice "new"], Left (DecidedOtherwise (reset []) [reset [aliceKey]]))
                , (successor, [reset [aliceKey]], Left (person' RecoveryNotAuthorized))
                , (approved, [reset [aliceKey], addKey alice "new"], Left (LacksPermission Recovery))
                ]
        it "AU9 招待で足せるパスキーは一つだけで、使った招待は必ず終わらせる" do
            let
                inviting = after' 10 known approved [welcoming 70 bob]
                open = history <> [inviting]
                invited = [(Enrolled 10 0, Invitation bob (mkId 70))]
                attempt now who events = do
                    judged <- either (fail . show) pure (begun >>= \j -> put open j inviting)
                    pure (() <$ put open judged (writtenAt' now open 11 (10 : known) who events))
                mismatch = Left (person' (InvitationInvalid TargetMismatch))
            attempt checkedNow invited (joining 70 bob "a") `shouldReturn` Right ()
            attempt checkedNow invited (joining 70 bob "a" <> [addKey bob "b"]) `shouldReturn` mismatch
            attempt checkedNow invited (joining 70 alice "a") `shouldReturn` mismatch
            attempt checkedNow invited [addKey bob "a"] `shouldReturn` Left (InvitationNotSpent (mkId 70))
            -- 二つの招待を使って、片方だけを終わらせる
            let
                both = after' 10 known approved [welcoming 70 bob, welcoming 71 bob]
                two = written (history <> [both]) 11 (10 : known) ((Enrolled 10 1, Invitation bob (mkId 71)) : invited)
            judged <- either (fail . show) pure (begun >>= \j -> put (history <> [both]) j both)
            (() <$ put (history <> [both]) judged (two (joining 70 bob "a")))
                `shouldBe` Left (InvitationNotSpent (mkId 71))
            attempt checkedNow approved (joining 70 bob "a")
                `shouldReturn` Left (person' (InvitationInvalid InvitationUnknown))
            attempt (addUTCTime 3600 checkedNow) invited (joining 70 bob "a")
                `shouldReturn` Left (person' (InvitationInvalid InvitationExpired))

        it "AU9 新しい利用者は、招待と同じ記録で登録して招く。登録のない利用者は招けない" do
            let
                carol = mkId 13
                registering = ActorEvent (ActorRegistered carol "carol" Person.Member)
            try (onward approved [registering, welcoming 70 carol]) `shouldReturn` Right ()
            try (onward approved [welcoming 70 carol]) `shouldReturn` Left (person' (UnknownActor carol))
            try (onward approved [welcoming 70 carol, registering])
                `shouldReturn` Left (person' (UnknownActor carol))
        it "AU9 並行した使用と取り消しは、順によらずに当てられる" do
            let
                inviting = after' 10 known approved [welcoming 70 bob]
                open = history <> [inviting]
                invited = [(Enrolled 10 0, Invitation bob (mkId 70))]
                withdrawing = [ActorEvent (ActorInvitationWithdrawn (mkId 70) why)]
                withdrawn = written open 11 (10 : known) approved withdrawing
                besides =
                    Record {
                        number = 12
                        , knowing = 10 : known
                        , by = invited
                        , time = checkedNow
                        , saidBy = saidBy withdrawn
                        , said = joining 70 bob "a"
                        , carries =
                            [ Revoking (Enrolled 10 0)
                            , Enrolling (permissionsOf (Passkey bob (keyNamed "a"))) Nothing SignsFromEnrolment
                            ]
                        }
                settled who = either (Left . show) Right (begun >>= \j -> putAll (open <> who) j (inviting : who))
            (() <$ settled [withdrawn]) `shouldBe` Right ()
            (() <$ settled [withdrawn, besides]) `shouldBe` Right ()
            settled [withdrawn, besides] `shouldBe` settled [besides, withdrawn]

    describe "AU10 サインイン" do
        let
            book = maybe (mkId 0) bookId (bookIdentity created)
            terms = SessionTerms (mkId 80) bob book laptop checkedNow (addUTCTime 3600 checkedNow) genesisEpoch
            starting t c = ActorEvent (ActorSignedIn (SessionStart t (PasskeyEvidence c "" "" "")))
            withBob = [theLaptop, asBob, bobSigns]
            session flaw = Left (NotAllowed [BookActorError (SessionInvalid flaw)])
            signedIn = after' 10 known withBob [starting terms bobKey]
            open = history <> [signedIn]
            inSession = [theLaptop, asBob, (Enrolled 10 0, Session bob laptop (mkId 80))]
            during now also events = do
                let
                    whole = open <> also
                judged <- either (fail . show) pure (begun >>= \j -> putAll whole j (signedIn : also))
                pure
                    (() <$ put whole judged (writtenAt' now whole 12 (10 : map number also <> known) inSession events))
        it "始めた端末・帳簿・時刻・パスキーが合わなければ断る。12時間を超えない" $
            for_
                [ (terms, bobKey, Right ())
                , (terms, aliceKey, session SessionTermsMismatch)
                , (terms {termsPeer = phone}, bobKey, session SessionTermsMismatch)
                , (terms {termsBook = mkId 99}, bobKey, session SessionTermsMismatch)
                , (terms {termsStartedAt = addUTCTime 1 checkedNow}, bobKey, session SessionTermsMismatch)
                , (terms {termsExpiresAt = checkedNow}, bobKey, session SessionPeriodInvalid)
                , (terms {termsExpiresAt = addUTCTime 43201 checkedNow}, bobKey, session SessionPeriodInvalid)
                ]
                \(t, c, expected) -> try (onward withBob [starting t c]) `shouldReturn` expected
        it "期限の内だけ使える。始めたパスキーを停止すれば、使えない" do
            during (addUTCTime 3599 checkedNow) [] renaming `shouldReturn` Right ()
            during (addUTCTime 3600 checkedNow) [] renaming `shouldReturn` session SessionOutsidePeriod
            during (addUTCTime (-1) checkedNow) [] renaming `shouldReturn` session SessionOutsidePeriod
            let
                stopped = written open 11 (10 : known) approved [ActorEvent (CredentialRevoked bob bobKey why)]
            during checkedNow [stopped] renaming
                `shouldReturn` Left (NotAllowed [BookActorError (RevokedCredential bobKey)])
        it "サインインは、承認の代わりにならない" do
            let
                required = written open 11 (10 : known) approved [ActorEvent (ApprovalPolicyChanged ApprovalRequired)]
                adopting = decided (unwrap begun) [adoptFrom (day 2027 7 1)]
            during checkedNow [required] renaming `shouldReturn` Right ()
            during checkedNow [required] adopting `shouldReturn` Left (NeedsApproval AccountingPolicyChange)
