-- | 記録の付随情報と、eyrie に渡す文書の変換（packages/eyrie/docs/design/08-owl.md 8.10）。
module Infrastructure.Codec.RemarkSpec (spec) where

import Control.Monad (unless)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), picosecondsToDiffTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Eyrie hiding (Enrollee (..), Proof (..))
import Test.Hspec
import Test.QuickCheck (chooseInteger, forAll, withNumTests, (===))

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Authority
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book.Step.Standpoint (Enrolled (..))
import Domain.Membership (MemberRole (Owner))
import Domain.Shared.Id (parseId)
import Infrastructure.Codec.Document (fromStoredDocument)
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


-- 全文書を再符号化する比較用の読み方。
referenceRemark :: Document r -> Either String Remark
referenceRemark document = do
    bodyDocument <- traverse (const (Left "付随情報に、抹消できる値がある")) document
    remark <- case bodyDocument of
        Fields entries
            | [("as", speaker), ("at", Written at), ("using", used)] <- named entries ->
                Remark
                    <$> speakerFrom speaker
                    <*> maybe (Left "時刻を読めない") Right (iso8601ParseM (T.unpack at))
                    <*> fromStoredDocument used
        _ -> Left "付随情報の欄が違う"
    again <- toRemark remark
    unless (again == bodyDocument) (Left "付随情報の書き方が違う")
    pure remark
    where
        named entries = [(fieldNameText name, value) | (name, value) <- Map.toAscList entries]
        speakerFrom = \case
            Fields entries -> case named entries of
                [("name", Written name)] -> Right (SaidToBe name)
                [("actor", Written actor)] -> maybe (Left "利用者の識別子でない") (Right . RegisteredAs) (parseId actor)
                _ -> Left "誰として書いたかを読めない"
            _ -> Left "誰として書いたかを読めない"


spec :: Spec
spec = describe "Infrastructure.Codec.Remark" $ do
    it "通常秒とピコ秒を含む時刻は ISO 8601 の復号と再符号化に一致する" $
        withNumTests 1000 $
            forAll (chooseInteger (0, 9999)) \year ->
                forAll (chooseInteger (0, 86399)) \second ->
                    forAll (chooseInteger (0, 999999999999)) \pico ->
                        let
                            time = UTCTime (fromGregorian year 2 28) (picosecondsToDiffTime (second * 1000000000000 + pico))
                            encoded = toRemark (plain (SaidToBe "owner") time)
                        in
                            (encoded >>= fromRemark) === (encoded >>= referenceRemark)

    it "日付・時刻・小数の境界と不正表記でも拒否理由を変えない" do
        let
            compareAt text = do
                let
                    document =
                        fields [("as", fields [("name", Written "owner")]), ("at", Written text), ("using", List [])]
                            :: Document Plain
                fromRemark document `shouldBe` referenceRemark document
        for_ ["0000-01-01", "1900-02-29", "2000-02-29", "2027-00-01", "2027-04-31", "9999-12-31"] \date ->
            for_ ["00:00:00", "23:59:59", "23:59:60", "24:00:00", "00:60:00", "00:00:６0"] \clock ->
                for_ ["", ".", ".0", ".1", ".10", ".000000000001", ".1234567890123"] \suffix ->
                    compareAt (date <> "T" <> clock <> suffix <> "Z")

    it "欄ごとの正規形検査は全文書との照合と復号値も拒否理由も一致する" do
        for_ remarks \remark -> do
            document <- expectRight "付随情報" (toRemark remark)
            let
                variants key value = case (fieldNameText key, value) of
                    ("as", _) ->
                        [ value
                        , fields [("actor", Written "00000000-0000-0000-0000-00000000000B")]
                        , fields [("name", Written "x"), ("extra", Null)]
                        , Null
                        ]
                    ("at", _) ->
                        [value, Written "2026-12-28T00:00:00.000Z", Written "2026-12-28T00:00:00+00:00", Written "invalid"]
                    ("using", List xs) -> [value, List (reverse xs), List (xs <> xs), Null]
                    _ -> [value, Null]
            case document of
                Fields outer -> for_ (Map.traverseWithKey variants outer) \changed ->
                    fromRemark (Fields changed) `shouldBe` referenceRemark (Fields changed)
                _ -> expectationFailure "付随情報の欄がない"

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
