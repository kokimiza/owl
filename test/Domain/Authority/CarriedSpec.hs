-- | 記録に付いている操作が、イベントと食い違えば断ること（eyrie の設計書 8.11）。攻撃の試験を含む。
module Domain.Authority.CarriedSpec (spec) where

import Data.Foldable (for_)
import Data.Set (Set)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Approval (Operation (..))
import Domain.Actor.Invitation (invitationKeyOf, mkInvitationSecret)
import Domain.Actor.Registry (ActorEvent (..), ApprovalPolicy (..))
import Domain.Authority
import Domain.Authority.Carried
import Domain.Authority.Key
import Domain.Authority.Recorded
import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.Membership (MemberRole (..), MembershipEvent (..), mkOrganizationRootKey)
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.PasskeyFixture (otherPublicKey, testPublicKey)
import Support.Personnel
import Support.Stepping (decided)

import Domain.Actor.Registry qualified as Person


spec :: Spec
spec = describe "Domain.Authority.Carried" do
    created <- runIO bookCreated
    let
        history = settledBook created
        onward = written history 10 [0 .. 3]
        attempt above r = do
            judged <- either (fail . show) pure (putAll above nothingJudged above)
            pure (() <$ put above judged r)
        try = attempt history
        refused = Left CarriesOtherChanges
        renaming = decided nothingJudged {judgedBook = created} [ChangeBookSetting (RenameBook "甲") why]
        registering = [ActorEvent (ActorRegistered (mkId 13) "carol" Person.Member)]
        revokingLaptop = onward approved [MembershipEvent (PeerRevoked laptop why Nothing), rotated]
        promoting = onward approved [MembershipEvent (PeerRoleChanged laptop Owner)]
        nextCode = (Enrolled person 0, RecoveryKey)
        principals = Set.fromList . map (Already . fst)
        handedIn r = [(name, to) | Carried (HandingKey name to) _ <- carries r]

    describe "余分な操作と、足りない操作" do
        it "登録を紛れ込ませた記録も、付け忘れた記録も断る" do
            let
                smuggled =
                    Carried
                        (Enrolling (permissionsOf (Device (mkId 9) Owner)) Nothing SignsWhenUsed)
                        (Just (DeviceVerifier (signing 9)))
            try (onward approved renaming) `shouldReturn` Right ()
            try (onward approved renaming) {carries = [smuggled]} `shouldReturn` refused
            try revokingLaptop `shouldReturn` Right ()
            try revokingLaptop {carries = smuggled : carries revokingLaptop} `shouldReturn` refused
            for_ (lacking (carries revokingLaptop)) \fewer ->
                try revokingLaptop {carries = fewer} `shouldReturn` refused

        it "本文と違う権限での登録は断る" do
            let
                r = onward approved [adding 51 (mkId 3) 3 Viewer]
                wider = \case
                    Enrolling _ old how -> Enrolling (permissionsOf (Device (mkId 3) Owner)) old how
                    other -> other
            try r {carries = map (changing wider) (carries r)} `shouldReturn` refused

        it "AU12 登録されるパスキーの署名を求めない形に、付け替えられない" do
            let
                r = onward approved [addKey bob "二つ目"]
                unproven = \case
                    Enrolling permissions old SignsFromEnrolment -> Enrolling permissions old SignsWhenUsed
                    other -> other
            try r `shouldReturn` Right ()
            try r {carries = map (changing unproven) (carries r)} `shouldReturn` refused

    describe "本文と違う公開鍵" do
        let
            invitationKey n = InvitationVerifier (invitationKeyOf (assured (mkInvitationSecret (bytes n))))
            passkeys = PasskeyVerifier otherPublicKey
            devices = DeviceVerifier (signing 77)
            cases =
                [ ("端末の追加", onward approved [adding 51 (mkId 3) 3 Viewer], devices)
                , ("パスキーの追加", onward approved [addKey bob "二つ目"], passkeys)
                , ("招待", onward approved [welcoming 70 bob], invitationKey 77)
                , ("FR-MEM-003 復旧", onward [nextCode] [recovered, rotated], devices)
                , ("役割の引き上げ。前の登録と違う鍵に差し替える", promoting, devices)
                ]
            recovered =
                MembershipEvent
                    (OwnerRecovered (mkId 3) (signing 3) (exchange 3) (assured (mkOrganizationRootKey (bytes 102))) "")
        for_ cases \(what, honest, stranger) -> it what do
            try honest `shouldReturn` Right ()
            let
                enrols = \case
                    Carried (Enrolling {}) (Just _) -> True
                    _ -> False
                swapping key c = if enrols c then c {verifiedBy = key} else c
            -- 差し替える相手が、本当にある
            length (filter enrols (carries honest)) `shouldBe` 1
            for_ [Just stranger, Nothing, Just (recoveryKey 1)] \key ->
                try honest {carries = map (swapping key) (carries honest)} `shouldReturn` refused

        it "最初の記録の、端末の鍵と復旧の鍵" $
            for_ history \r ->
                if number r /= 0
                    then pure ()
                    else do
                        let
                            attemptFirst first' = () <$ put [first'] nothingJudged first'
                        attemptFirst r `shouldBe` Right ()
                        for_ [0, 1] \at -> do
                            let
                                swapped = replacing at (\c -> c {verifiedBy = Just (recoveryKey 77)}) (carries r)
                            attemptFirst r {carries = swapped} `shouldBe` refused

        it "次の復旧の鍵に、使い終えた鍵や、これまでの鍵、別の種類の鍵は使えない" do
            let
                honest = onward [nextCode] registering
                with key = honest {carries = replacing 0 (\c -> c {verifiedBy = key}) (carries honest)}
            try honest `shouldReturn` Right ()
            for_
                [ Just (recoveryKey 9)
                , Just (recoveryKey (100 + person))
                , Just (DeviceVerifier (signing 77))
                , Nothing
                ]
                \key ->
                    try (with key) `shouldReturn` refused

        it "FR-MEM-003 復旧の鍵を使う記録は、何を行う記録でも、次の鍵を一つだけ登録する" do
            let
                honest = onward [nextCode] registering
                successors = take 1 (carries honest)
            for_ [0, 2] \times ->
                try honest {carries = concat (replicate times successors) <> drop 1 (carries honest)}
                    `shouldReturn` refused

        it "鍵のない主体に、鍵は付けられない" do
            let
                r = onward approved registering
            try r {carries = map (\c -> c {verifiedBy = Just (PasskeyVerifier testPublicKey)}) (carries r)}
                `shouldReturn` refused

    describe "FR-MEM-004 記録の鍵の渡し先" do
        it "失効では、残る端末と、今の復旧の鍵に、新しい鍵を渡す" do
            handedIn revokingLaptop `shouldBe` [(recordKey 10, principals [thePhone, nextCode])]
            handedIn (onward approved [rotated])
                `shouldBe` [(recordKey 10, principals [thePhone, theLaptop, nextCode])]

        it "復旧の鍵を使えば、使い終えた鍵の代わりに、次の鍵に渡す" do
            let
                r = onward [nextCode] [MembershipEvent (PeerRevoked laptop why Nothing), rotated]
                everyone = Set.insert (EnrolledAlong 0) (principals [thePhone])
            -- 後継は過去の記録も開けなければならないので、これまでの鍵も渡し直す
            handedIn r `shouldBe` [(recordKey n, everyone) | n <- [0, person, 10]]
            try r `shouldReturn` Right ()

        it "FR-EYR-131 復旧の鍵を使う記録は、何を行う記録でも、新しい鍵を一つ渡す。使い終えた鍵が持つ鍵では、続きを書けない" do
            let
                r = onward [nextCode] registering
                isNew c = case change c of HandingKey name _ -> name == recordKey 10; _ -> False
                without = r {carries = filter (not . isNew) (carries r)}
            map fst (handedIn r) `shouldBe` [recordKey 0, recordKey person, recordKey 10]
            try r `shouldReturn` Right ()
            try without `shouldReturn` refused
            try r {carries = carries r <> filter isNew (carries r)} `shouldReturn` refused

        it "端末を足す・役割を引き上げると、これまでの鍵を、足した端末にも渡す" do
            let
                everyone = Set.insert (EnrolledAlong 0) (principals [thePhone, theLaptop, nextCode])
            handedIn (onward approved [adding 51 (mkId 3) 3 Viewer])
                `shouldBe` [(recordKey n, everyone) | n <- [0, person]]
            handedIn promoting `shouldBe` [(recordKey n, everyone) | n <- [0, person]]

        it "同じ端末の有効な登録が二つあれば、主体ごとに数える" do
            let
                twice n = written history n [0 .. 3] approved [adding 51 (mkId 3) n Viewer]
                both = history <> [twice 8, twice 9]
                r = written both 10 (8 : 9 : [0 .. 3]) approved [rotated]
            map snd (handedIn r)
                `shouldBe` [ Set.union
                                (principals [thePhone, theLaptop, nextCode])
                                (Set.fromList [Already (Enrolled 8 0), Already (Enrolled 9 0)])
                           ]
            attempt both r `shouldReturn` Right ()
            attempt both (handingTo (Set.delete (Already (Enrolled 8 0))) r) `shouldReturn` refused

        it "渡し先が一つでも足りないか、余れば断る" do
            let
                gone = Already (fst theLaptop)
                changes =
                    ("失効した端末にも渡す", Set.insert gone)
                        : ("利用者に渡す", Set.insert (Already (fst asAlice)))
                        : [ ("一つ欠ける", Set.delete p)
                          | (_, to) <- handedIn revokingLaptop
                          , p <- Set.toList to
                          ]
            length changes `shouldBe` 4
            for_ changes \(what, f) ->
                (,) what <$> try (handingTo f revokingLaptop) `shouldReturn` (what :: String, refused)

        it "新しい鍵と書いて、これまでの鍵を渡し直すことはできない" do
            let
                reused = \case
                    HandingKey _ to -> HandingKey (recordKey 0) to
                    other -> other
            try revokingLaptop {carries = map (changing reused) (carries revokingLaptop)} `shouldReturn` refused

        it "失効の理由などが違っても、渡し先は変わらない" $
            handedIn (onward approved [MembershipEvent (PeerRevoked laptop (reason "紛失") Nothing), rotated])
                `shouldBe` handedIn revokingLaptop

    describe "断られた記録で登録された主体" do
        let
            swapped =
                let
                    r = onward approved [adding 51 (mkId 3) 3 Viewer]
                in
                    r {
                        carries = replacing 0 (\c -> c {verifiedBy = Just (DeviceVerifier (signing 77))}) (carries r)
                        , isTaken = False
                        }
            rogue = Already (Enrolled 10 0)
            above = history <> [swapped]
            next = written above 11 (10 : [0 .. 3])
            everyone = principals [thePhone, theLaptop, nextCode]
            rotating = next approved [rotated]
        it "本文と違う鍵の登録は、断られる" $
            attempt history swapped {isTaken = True} `shouldReturn` refused
        it "FR-MEM-004 その後の鍵の更新で、渡し先に数えない。渡せば断る" do
            handedIn rotating `shouldBe` [(recordKey 11, everyone)]
            attempt above rotating `shouldReturn` Right ()
            attempt above (handingTo (Set.insert rogue) rotating) `shouldReturn` refused
        it "FR-MEM-004 これまでの鍵を渡し直すときも、渡し先に数えない" $
            handedIn (next approved [adding 50 (mkId 4) 4 Viewer])
                `shouldBe` [(recordKey n, Set.insert (EnrolledAlong 0) everyone) | n <- [0, person]]
        it "同じ端末名の正しい登録を足すとき、引き継ぐ元にしない" do
            let
                r = written above 11 (10 : [0 .. 3]) approved [adding 51 (mkId 3) 4 Viewer]
            [former | Carried (Enrolling _ former _) _ <- carries r] `shouldBe` [Nothing]
            attempt above r `shouldReturn` Right ()
        it "同じ名前の端末を失効させる記録は、その主体も止める" do
            let
                twin =
                    let
                        r = onward approved [adding 51 laptop 3 Owner]
                    in
                        r {isTaken = False}
                both = history <> [twin]
                gone =
                    written both 11 (10 : [0 .. 3]) approved [MembershipEvent (PeerRevoked laptop why Nothing), rotated]
                raising = written both 11 (10 : [0 .. 3]) approved [MembershipEvent (PeerRoleChanged laptop Owner)]
            Set.fromList [p | Carried (Revoking p) _ <- carries gone]
                `shouldBe` Set.fromList [Enrolled 3 0, Enrolled 10 0]
            attempt both gone `shouldReturn` Right ()
            -- 役割の引き上げで、断られた登録の鍵にすり替わらない
            [(former, key) | Carried (Enrolling _ former _) key <- carries raising]
                `shouldBe` [(Just (Enrolled 3 0), Just (DeviceVerifier (signing 2)))]
        it "FR-MEM-003 復旧は、断られた登録の端末も止める" do
            let
                r =
                    next
                        [nextCode]
                        [ MembershipEvent
                            (OwnerRecovered (mkId 3) (signing 5) (exchange 5) (assured (mkOrganizationRootKey (bytes 102))) "")
                        , rotated
                        ]
            [p | Carried (Revoking p) _ <- carries r] `shouldContain` [Enrolled 10 0]
            attempt above r `shouldReturn` Right ()
        it "ほかの記録に添えて止められる。採用されている主体の失効は、添えられない" do
            let
                with p = (next approved renaming) {carries = [Carried (Revoking p) Nothing]}
            attempt above (with (Enrolled 10 0)) `shouldReturn` Right ()
            attempt above (with (Enrolled 3 0)) `shouldReturn` refused
        it "FR-MEM-004 止められるのは、端末を管理できる者だけ" do
            let
                stoppedBy who = (next who renaming) {carries = [Carried (Revoking (Enrolled 10 0)) Nothing]}
            attempt above (next [theLaptop] renaming) `shouldReturn` Right ()
            attempt above (stoppedBy [theLaptop]) `shouldReturn` Left ChangesBeyondAuthority
            attempt above (stoppedBy approved) `shouldReturn` Right ()
        it "渡ってしまった鍵を挙げる。新しい鍵は含まない" do
            let
                after' = basisAfter (above <> [rotating]) (11 : 10 : [0 .. 3]) approved
            exposed (basisAfter history [0 .. 3] approved) `shouldBe` Map.empty
            exposed after'
                `shouldBe` Map.singleton (Enrolled 10 0) (Set.fromList [recordKey 0, recordKey person])

    describe "断られた記録で登録された許し" do
        let
            required = onward approved [ActorEvent (ApprovalPolicyChanged ApprovalRequired)]
            -- 承認が任意に戻る記録に、余分な登録が紛れていて断られた
            waiving =
                ( written
                    (history <> [required])
                    11
                    (10 : [0 .. 3])
                    approved
                    [ActorEvent (ApprovalPolicyChanged ApprovalOptional)]
                ) {
                    isTaken = False
                    }
            above = history <> [required, waiving]
            seen = 11 : 10 : [0 .. 3]
        it "承認が任意に戻ったことにはならない" do
            attempt above (written above 12 seen [thePhone] [invite 60])
                `shouldReturn` Left (NeedsApproval PeerAdministration)
            attempt above (written above 12 seen approved [invite 60]) `shouldReturn` Right ()
        it "許しの有無で変わる、復旧の鍵での利用者の登録もできない" do
            let
                r = written above 12 seen [nextCode] registering
            attempt above r `shouldReturn` Left ChangesBeyondAuthority
        it "採用された記録で任意に戻し直せる" do
            let
                renewed = written above 12 seen approved [ActorEvent (ApprovalPolicyChanged ApprovalOptional)]
            [() | Carried (Enrolling permissions _ _) _ <- carries renewed, permissions == permissionsOf Waiver]
                `shouldBe` [()]
            attempt above renewed `shouldReturn` Right ()

    it "書いた者が持たない鍵は、渡し直しを求めない" do
        let
            r = onward approved [adding 51 (mkId 3) 3 Viewer]
            basis' = basisAfter history [0 .. 3] approved
            foreign' = Map.singleton (recordKey 50) (Set.singleton (fst theLaptop))
            names b =
                [ name | Right demands <- [requiredOf b (said r)], Exactly (Carried (HandingKey name _) _) <- demands
                ]
        names basis' `shouldBe` [recordKey 0, recordKey person]
        names basis' {holders = Map.union foreign' (holders basis')}
            `shouldBe` [recordKey 0, recordKey person]


changing :: (Change p -> Change p) -> Carried p -> Carried p
changing f c = c {change = f (change c)}


handingTo :: (Set (Recipient (Enrolled Int)) -> Set (Recipient (Enrolled Int))) -> Record -> Record
handingTo f r = r {carries = map (changing one) (carries r)}
    where
        one = \case
            HandingKey name to -> HandingKey name (f to)
            other -> other


replacing :: Int -> (a -> a) -> [a] -> [a]
replacing at f xs = [if n == at then f x else x | (n, x) <- zip [0 ..] xs]


-- | 一つずつ欠いたもの。
lacking :: [a] -> [[a]]
lacking xs = [[x | (m, x) <- numbered, m /= n] | (n, _) <- numbered]
    where
        numbered = zip [0 :: Int ..] xs
