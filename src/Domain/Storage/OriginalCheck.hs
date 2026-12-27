{- | 原本の照合の合否（設計書 6.21.3、FR-STG-003）。

期待する内容のハッシュと、実際に読んだ内容のハッシュを比べて、検証の記録を作る。どの経路（取込・取得・発見・照合）で
読んだ原本でも、同じ規則で判定する。
-}
module Domain.Storage.OriginalCheck
    ( checkContent
    , ReadCheck (..)
    , checkRead
    , OriginalStanding (..)
    , deriveOriginalStanding
    )
where

import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (mapMaybe)
import Data.Time.Clock (UTCTime)

import Domain.Shared.Actor (Actor)
import Domain.Shared.Digest (ContentHash, digestAlgorithm)
import Domain.Storage.Location


-- | 内容のハッシュの照合。読めなかったときは、その理由を結果にする。
checkContent
    :: VerificationId
    -> LocationId
    -> UTCTime
    -> Actor
    -> ContentHash
    -> Either VerificationResult ContentHash
    -> Verification
checkContent i location at actor expected observed =
    Verification {
        verificationId = i
        , verifiedLocation = location
        , verificationKind = ContentHashVerified
        , verifiedAt = at
        , verifiedBy = actor
        , verificationMethod = digestAlgorithm expected
        , expectedHash = Just expected
        , observedHash = either (const Nothing) Just observed
        , verificationResult = either id compared observed
        }
    where
        compared actual
            | actual == expected = Passed
            | otherwise = Failed HashMismatch


-- | 保存先から直接読み出して照合したときに残す記録：所在の状態と、存在・読み出し・内容の検証。
data ReadCheck = ReadCheck {
    readAvailability :: Availability
    , readVerifications :: NonEmpty Verification
    }
    deriving stock (Eq, Show)


checkRead
    :: (VerificationId, VerificationId, VerificationId)
    -> LocationId
    -> UTCTime
    -> Actor
    -> ContentHash
    -> Either VerificationResult ContentHash
    -> ReadCheck
checkRead (existenceId, readableId, contentId) location at actor expected observed =
    ReadCheck {
        readAvailability = either (const Unknown) (const Online) observed
        , readVerifications =
            performed existenceId StorageObjectExists "local/existence" existence
                :| [ performed readableId StorageObjectReadable "local/read" readable
                   , checkContent contentId location at actor expected observed
                   ]
        }
    where
        readable = either id (const Passed) observed
        -- 読み出せた原本は存在する。読取エラーだけでは不在と断定できない
        existence = case readable of
            Passed -> Passed
            Failed ObjectNotFound -> readable
            _ -> NotPerformed "ExistenceUnknown"
        performed i kind method = Verification i location kind at actor method Nothing Nothing


-- | 記録から分かる原本の状態。確かめていないことを、確かめたことにしない。
data OriginalStanding
    = -- | 所在がないか、内容の一致を確かめていない
      OriginalUnchecked
    | -- | 内容の一致を確かめた所在がある
      OriginalVerified
    | OriginalMissing
    | OriginalAltered
    deriving stock (Bounded, Enum, Eq, Ord, Show)


{- | 証憑の有効な所在から、原本の状態を導く（重い状態ほど後の構成子）。所在ごとの状態は最も新しい照合と観測で決まり（ST4）、
一つの所在の改変や欠落は、ほかの所在の一致で隠さない。
-}
deriveOriginalStanding :: [StorageLocation] -> OriginalStanding
deriveOriginalStanding locations =
    case mapMaybe standingAt locations of
        [] -> OriginalUnchecked
        standings -> maximum standings
    where
        standingAt location
            | (observedAvailability <$> currentObservation location) == Just Missing = Just OriginalMissing
            | otherwise = snd . maximum <$> nonEmpty (conclusions location)
        -- 同じ時刻に食い違えば、重い方を採る
        conclusions location =
            [ (verifiedAt v, standing)
            | v <- locationVerifications location
            , verificationKind v == ContentHashVerified
            , Just standing <- [concluded (verificationResult v)]
            ]
        -- 読めなかった照合は、内容について何も言わない
        concluded = \case
            Passed -> Just OriginalVerified
            Failed HashMismatch -> Just OriginalAltered
            Failed ObjectNotFound -> Just OriginalMissing
            _ -> Nothing
