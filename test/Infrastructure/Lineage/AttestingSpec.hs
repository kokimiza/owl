{- | 記録の後の証言と、記録の外の控え（packages/eyrie/docs/design/11-owl-interplay.md 11.10）。

保存した後の失敗を「書けなかった」と返すと、同じ取引を二度記録させてしまう。どの失敗でも、書いた記録が残り、注意が付くことを
確かめる。
-}
module Infrastructure.Lineage.AttestingSpec (spec) where

import Data.ByteArray (ScrubbedBytes)
import Data.List (isInfixOf, isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Eyrie hiding (Judged, Refusal, Standpoint (..), Trouble)
import System.Directory (listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Hspec

import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (DataKeyRotated))
import Infrastructure.Crypto.KeyStore
import Infrastructure.Lineage.Exchange
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Support.Fixtures
import Support.Lineage
import Support.TempDir (copyDirectory, withTempDir)


spec :: Spec
spec = describe "Infrastructure.Lineage.Attesting" do
    it "FR-EYR-036 帳簿を作ると控えができ、記録するたびに新しくなる" $ making \made -> do
        founded <- copyOf made
        founded `shouldNotBe` Nothing
        written <- rotating (desk made) made (held made) 2 >>= expectRight "記録"
        after' <- copyOf made
        after' `shouldNotBe` Nothing
        after' `shouldNotBe` founded
        noticesOf written `shouldBe` []
        again <- reopened (desk made) made
        noticesOf again `shouldBe` []

    it "FR-EYR-036 フォルダが巻き戻っていれば、開いたときに注意を付ける。書いた記録は残る" $
        making \made -> withTempDir \elsewhere -> do
            copyDirectory (folder made) (elsewhere </> "old")
            _ <- purchasing made 2
            removeDirectoryRecursive (folder made)
            copyDirectory (elsewhere </> "old") (folder made)
            old <- reopened (desk made) made
            noticesOf old `shouldBe` [BehindControl]
            written <- rotating (desk made) made old 2 >>= expectRight "記録"
            noticesOf written `shouldBe` [BehindControl]
            headsOf written `shouldNotBe` headsOf old
            again <- reopened (desk made) made
            headsOf again `shouldBe` headsOf written

    it "FR-EYR-036 控えがないか読めなければ、一致とせず、確かめられないと知らせて開く" $ making \made -> do
        lost <- reopened (losing (Right Nothing) made) made
        noticesOf lost `shouldBe` [ControlUnconfirmed]
        unread <- reopened (losing (Left KeyStoreUnavailable) made) made
        noticesOf unread `shouldBe` [ControlUnconfirmed]

    it "FR-EYR-036 控えを置けなくても、書いた記録は残る。次に置ければ、注意は解ける" $ making \made -> do
        written <- rotating (unkept (desk made)) made (held made) 2 >>= expectRight "記録"
        noticesOf written `shouldBe` [AttestationFailed]
        headsOf written `shouldNotBe` headsOf (held made)
        again <- reopened (desk made) made
        headsOf again `shouldBe` headsOf written
        next <- rotating (desk made) made written 3 >>= expectRight "次の記録"
        noticesOf next `shouldBe` []

    it "FR-EYR-036 控えを置けなくても、帳簿は作れる" $ makingAt unkept \made -> do
        noticesOf (held made) `shouldBe` [AttestationFailed]
        again <- reopened (desk made) made
        headsOf again `shouldBe` headsOf (held made)

    it "FR-MEM-005 封筒を作れなくても、書いた記録は残る。鍵を読めるようになれば、開いたときに注意は付かない" $ making \made -> do
        written <-
            keysFailingOnceWritten made >>= \at -> rotating at made (held made) 2 >>= expectRight "記録"
        noticesOf written `shouldContain` [EnvelopesUndelivered]
        again <- reopened (desk made) made
        headsOf again `shouldBe` headsOf written
        headsOf again `shouldNotBe` headsOf (held made)

    it "始末をしても、前の注意は消えず、重ならない" $ making \made -> case held made of
        OpenLineage r _ -> do
            let
                warned = OpenLineage r [StorageNotice DiscardsUnread]
            once <- settling (desk made) (localStore (folder made)) warned >>= expectRight "始末"
            noticesOf once `shouldBe` [StorageNotice DiscardsUnread]
            wrote <- rotating (desk made) made once 2 >>= expectRight "記録"
            noticesOf wrote `shouldBe` [StorageNotice DiscardsUnread]
    where
        copyOf made = witnessCopy (desk made) >>= expectRight "控え"
        rotating at made book version =
            recordIn
                at
                (localStore (folder made))
                book
                (saying (MembershipEvent (DataKeyRotated version) :| []))
        reopened at made =
            openLineage (organization made) at (localStore (folder made)) >>= expectRight "開く"


headsOf :: OpenLineage -> Set CommitId
headsOf (OpenLineage r _) = adoptedHeads (calculated r)


-- | 控えを読むと、いつも同じ答えを返す置き場。
losing :: Either KeyStoreError (Maybe ScrubbedBytes) -> Made -> Desk
losing answer made =
    (desk made) {
        deskStore = keys {fetchSecret = \name -> if isCopy name then pure answer else fetchSecret keys name}
        }
    where
        keys = deskStore (desk made)


-- | 控えだけを置けない置き場。
unkept :: Desk -> Desk
unkept at =
    at {
        deskStore =
            keys {
                storeSecret = \name bytes ->
                    if isCopy name then pure (Left KeyStoreUnavailable) else storeSecret keys name bytes
                }
        }
    where
        keys = deskStore at


-- | 新しい記録が保存されると、それから先は、記録の鍵を読めない置き場。
keysFailingOnceWritten :: Made -> IO Desk
keysFailingOnceWritten made = do
    before' <- commits
    pure
        (desk made) {
            deskStore =
                keys {
                    fetchSecret = \name -> do
                        now <- commits
                        if "/record/" `isInfixOf` name && now /= before'
                            then pure (Left KeyStoreUnavailable)
                            else fetchSecret keys name
                    }
            }
    where
        keys = deskStore (desk made)
        commits = listDirectory (folder made </> "commits")


isCopy :: String -> Bool
isCopy = ("/credential/witness" `isSuffixOf`)
