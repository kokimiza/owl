-- | 記録の付随情報と、eyrie に渡す文書の変換（packages/eyrie/docs/design/08-owl.md 8.10）。
module Infrastructure.Codec.RemarkSpec (spec) where

import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), picosecondsToDiffTime)
import Eyrie hiding (Enrollee (..), Proof (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Authority
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book.Step.Standpoint (Enrolled (..))
import Domain.Membership (MemberRole (Owner))
import Infrastructure.Codec.Remark
import Support.Fixtures (assured, checkedNow, expectRight, mkId)


remarks :: [Remark]
remarks =
    [ Remark who time with
    | who <- [SaidToBe "owner", SaidToBe "山田 太郎", RegisteredAs (mkId 11)]
    , time <-
        [ checkedNow
        , UTCTime (fromGregorian 2026 12 31) 86400
        , UTCTime (fromGregorian 2027 1 1) (picosecondsToDiffTime 123456789012)
        ]
    , with <-
        [ Map.empty
        , Map.singleton (Enrolled name 0) Set.empty
        , Map.fromList
            [ (Enrolled name 0, permissionsOf (Device (mkId 1) Owner))
            , (Enrolled name 2, Set.singleton Unattended)
            ]
        ]
    ]
    where
        name = assured (commitId (DigestName "sha256/commit/1") (BS.replicate 32 7))


-- | 権限を使わない付随情報。
plain :: Speaker -> UTCTime -> Remark
plain who time = Remark who time Map.empty


fields :: [(T.Text, Document r)] -> Document r
fields pairs = Fields (Map.fromList [(name, value) | (key, value) <- pairs, Just name <- [fieldName key]])


spec :: Spec
spec = describe "Infrastructure.Codec.Remark" $ do
    it "AU6 誰として書いたかと時刻を、書いて読むと元に戻る" $
        for_ remarks \remark ->
            (toRemark remark >>= fromRemark) `shouldBe` Right remark

    it "名乗っただけの名前が、利用者の識別子と同じ文字列でも、登録した利用者にはならない" $ do
        document <- expectRight "付随情報" (toRemark (plain (RegisteredAs (mkId 11)) checkedNow))
        let
            identifiers =
                [ text | Fields outer <- [document], Fields inner <- Map.elems outer, Written text <- Map.elems inner
                ]
        length identifiers `shouldBe` 1
        for_ identifiers \text -> do
            let
                posing = plain (SaidToBe text) checkedNow
            (toRemark posing >>= fromRemark) `shouldBe` Right posing
            toRemark posing `shouldNotBe` Right document

    it "書けない時刻なら、書かずに断る" $
        toRemark (plain (SaidToBe "owner") (UTCTime (fromGregorian 12026 1 1) 0)) `shouldSatisfy` isLeft

    it "AU6 段を書き足したもの、両方の名前を書いたもの、欄の足りないもの、別の書き方を、どれも読まない" $ do
        let
            rest = [("using", List [])]
            named = ("as", fields [("name", Written "owner")])
            actor = "00000000-0000-0000-0000-00000000000b"
            time = ("at", Written "2026-12-28T00:00:00Z")
            reads' = fromRemark :: Document Plain -> Either String Remark
        reads' (fields ([named, time] <> rest)) `shouldSatisfy` either (const False) (const True)
        reads' (fields ([("as", fields [("actor", Written actor)]), time] <> rest))
            `shouldSatisfy` either (const False) (const True)
        for_
            [ fields (rest <> [named, time, ("strength", Written "approved")])
            , fields
                (rest <> [("as", fields [("name", Written "owner"), ("strength", Written "approved")]), time])
            , fields (rest <> [("as", fields [("name", Written "owner"), ("actor", Written actor)]), time])
            , fields (rest <> [("as", fields [("actor", Written "owner")]), time])
            , fields (rest <> [("as", fields [("actor", Written (T.toUpper actor))]), time])
            , fields (rest <> [("as", fields []), time])
            , fields (rest <> [("as", Written "owner"), time])
            , fields (rest <> [("as", fields [("name", Redactable (Written "owner"))]), time])
            , fields (rest <> [named])
            , fields (rest <> [time])
            , fields (rest <> [named, ("at", Written "2026-12-28T00:00:00.000Z")])
            , fields (rest <> [named, ("at", Written "2026-12-28")])
            , fields (rest <> [named, ("at", Null)])
            , fields [named, time]
            , fields [named, time, ("using", Null)]
            , fields [named, time, ("using", Fields Map.empty)]
            , Null
            ]
            \document -> (document, reads' document) `shouldSatisfy` (isLeft . snd)
