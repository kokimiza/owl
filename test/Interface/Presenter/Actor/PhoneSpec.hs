module Interface.Presenter.Actor.PhoneSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.LocalTime (hoursToTimeZone)
import Test.Hspec

import Data.Text qualified as T

import Domain.Actor.Approval (ClaimStrength (..))
import Infrastructure.OpenBook (PhoneStep (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Actor.Phone
import Query.ActorView (SubjectView (..))


spec :: Spec
spec = describe "11.7.4 サインインと承認の画面" do
    it "FR-ACT-006 QR の準備・読み取り待ち・近くにある・つながった、を区別して示す" $
        length (nubOrd (map (phoneStage . presentPhone Japanese) stages)) `shouldBe` 4
    it "QR は読み取りを待つ間だけ示し、スマートフォンが現れたら消す" $
        map (phoneQr . presentPhone Japanese) stages `shouldBe` [Nothing, Just "QR", Nothing, Nothing]
    it "FR-ACT-008 中継サービスに伝わることを、QR を示す前から示す" $
        phoneLines (presentPhone Japanese (beginPhone (AskSignIn "Alice")))
            `shouldSatisfy` any (T.isInfixOf "中継サービス")
    it "FR-ACT-003 サインイン中なら、端末の時刻帯での期限を添える" do
        let
            subject = presentSubject Japanese (hoursToTimeZone 9)
            noon = UTCTime (fromGregorian 2027 1 1) (9 * 60 * 60 + 30 * 60)
        subject (Just noon) (SubjectView "山田" (Just SignedInClaim)) `shouldSatisfy` T.isInfixOf "18:30"
        subject Nothing (SubjectView "山田" (Just RegisteredClaim)) `shouldSatisfy` T.isInfixOf "本人確認なし"
    where
        stages =
            scanl (flip advancePhone) (beginPhone (AskSignIn "Alice")) [ShowQr "QR", PhoneFound, PhoneConnected]
