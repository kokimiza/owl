{-# LANGUAGE OrPatterns #-}

-- | 証憑（集約の子）。原本・記載事項の確認・差替や取下げの状態を持つ。
module Domain.Evidence.Record
    ( EvidenceId
    , EvidenceInput (..)
    , electronicOriginal
    , FieldReading (..)
    , EvidenceStatus (..)
    , Evidence (..)
    , evidenceId
    , originalArtifact
    , registrationOf
    , registeredLike
    , contentHash
    , evidenceKind
    , evidenceNote
    , evidenceCounterparty
    , extractedFields
    , fieldConfirmations
    , readField
    , isUnconfirmed
    , awaitsConfirmation
    , SearchItem (..)
    , unsearchableItems
    , evidenceStatus
    )
where

import Control.Monad (mfilter)
import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Domain.Evidence.Artifact
import Domain.Evidence.Document
import Domain.Evidence.MediaType (mediaTypeOf)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Digest (ContentHash)
import Domain.Shared.Id
import Domain.Shared.Reason
import Domain.Shared.Text (isBlank)


type EvidenceId = Id 'KEvidence


-- | 取得した原本。ハッシュ・大きさ・種類は Infrastructure がファイルから求めて渡す。
data EvidenceInput = EvidenceInput {
    eiArtifact :: ArtifactId
    , eiHash :: ContentHash
    , eiSize :: Integer
    , eiMediaType :: Text
    , eiOriginalName :: Text
    , eiAcquisition :: Acquisition
    , eiKind :: DocumentKind
    , eiCounterparty :: Maybe CounterpartyId
    -- ^ 取引先マスタの項目。書類に書かれた名称（'dfCounterpartyName'）とは別に持つ
    , eiNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 電子取引で受け取った原本の登録の内容（FR-EVD-001）。引数は、原本の識別子・内容のハッシュ・大きさ・元のファイル名・
取得した日時と人・書類の種類。取引先は、記載事項と取引先マスタを照らしてから結ぶ。
-}
electronicOriginal
    :: ArtifactId -> ContentHash -> Integer -> Text -> UTCTime -> Actor -> DocumentKind -> EvidenceInput
electronicOriginal artifact hash size fileName receivedAt receiver kind =
    EvidenceInput {
        eiArtifact = artifact
        , eiHash = hash
        , eiSize = size
        , eiMediaType = mediaTypeOf fileName
        , eiOriginalName = fileName
        , eiAcquisition = Acquisition ElectronicTransaction receivedAt receiver Nothing Nothing
        , eiKind = kind
        , eiCounterparty = Nothing
        , eiNote = Nothing
        }


-- | 記載事項の一項目の読み。利用者が確認していない抽出値を、確認済みとして扱わない。
data FieldReading a = ConfirmedValue a | UnconfirmedValue a | NotRecorded
    deriving stock (Eq, Show)


data EvidenceStatus = Current | Superseded EvidenceId Reason | Withdrawn Reason
    deriving stock (Data, Eq, Generic, Show)


data Evidence = Evidence {
    storedEvidenceId :: EvidenceId
    , storedKind :: DocumentKind
    , storedNote :: Maybe Text
    , storedCounterparty :: Maybe CounterpartyId
    -- ^ 取引先マスタへの参照。書類の原文（'dfCounterpartyName'）とは別（FR-MST-004）
    , storedArtifact :: OriginalArtifact
    , storedExtracted :: Maybe DocumentFields
    , storedConfirmations :: [DocumentFields]
    -- ^ 新しい確認が先頭
    , storedEvidenceStatus :: EvidenceStatus
    }
    deriving stock (Data, Eq, Generic, Show)


evidenceId :: Evidence -> EvidenceId
evidenceId = storedEvidenceId


originalArtifact :: Evidence -> OriginalArtifact
originalArtifact = storedArtifact


{- | いつ・誰が・何という名前のファイルを登録したか。同じファイルを二台で登録すると、ここだけが違う。

並べて小さい方が、早い登録になる。早い方は、その時点で手元にあったことを示す。
-}
registrationOf :: Evidence -> (UTCTime, Actor, Text)
registrationOf e = (acquiredAt acquisition, acquiredBy acquisition, artifactOriginalName artifact)
    where
        artifact = originalArtifact e
        acquisition = artifactAcquisition artifact


-- | @e@ の内容のまま、登録の時刻・人・ファイル名だけを @model@ とそろえた証憑。
registeredLike :: Evidence -> Evidence -> Evidence
registeredLike model e =
    e {
        storedArtifact =
            (originalArtifact e) {storedArtifactOriginalName = name, storedArtifactAcquisition = acquisition}
        }
    where
        (at, by, name) = registrationOf model
        acquisition = (artifactAcquisition (originalArtifact e)) {acquiredAt = at, acquiredBy = by}


contentHash :: Evidence -> ContentHash
contentHash = artifactHash . storedArtifact


evidenceKind :: Evidence -> DocumentKind
evidenceKind = storedKind


evidenceNote :: Evidence -> Maybe Text
evidenceNote = storedNote


evidenceCounterparty :: Evidence -> Maybe CounterpartyId
evidenceCounterparty = storedCounterparty


extractedFields :: Evidence -> Maybe DocumentFields
extractedFields = storedExtracted


-- | 利用者の確認の履歴（新しいものが先頭）。訂正しても前の確認は残る（E6）。
fieldConfirmations :: Evidence -> [DocumentFields]
fieldConfirmations = storedConfirmations


-- | 一項目の読み。確認があれば最新の確認だけを見る（確認で空にした項目に抽出値を持ち出さない）。
readField :: (DocumentFields -> Maybe a) -> Evidence -> FieldReading a
readField field e = case storedConfirmations e of
    latest : _ -> maybe NotRecorded ConfirmedValue (field latest)
    [] -> maybe NotRecorded UnconfirmedValue (storedExtracted e >>= field)


isUnconfirmed :: FieldReading a -> Bool
isUnconfirmed = \case
    UnconfirmedValue _ -> True
    ConfirmedValue _ -> False
    NotRecorded -> False


-- | 電子取引データの検索で条件にする記載事項（FR-ETX-003）。
data SearchItem = TransactionDateSearch | AmountSearch | CounterpartySearch
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 確認済みの値がなく、条件にしても見つけられない項目。検索は確認済みの値だけを見るので、
抽出しただけの値や、空のまま確認した項目は見つけられない。
-}
unsearchableItems :: Evidence -> [SearchItem]
unsearchableItems e =
    [TransactionDateSearch | not (isConfirmed (readField dfTransactionDate e))]
        <> [AmountSearch | not (isConfirmed (readField dfAmount e))]
        <> [ CounterpartySearch | not (isConfirmed (readField (mfilter (not . isBlank) . dfCounterpartyName) e))
           ]
    where
        isConfirmed = \case
            ConfirmedValue _ -> True
            UnconfirmedValue _ -> False
            NotRecorded -> False


{- | 集計と検索に使う記載事項（取引年月日・金額・取引先）に、利用者が確認していない抽出値が残っているか。
置き換えた・取り下げた証憑は、確認する意味がないので問わない。
-}
awaitsConfirmation :: Evidence -> Bool
awaitsConfirmation e =
    evidenceStatus e == Current
        && ( isUnconfirmed (readField dfTransactionDate e)
                || isUnconfirmed (readField dfAmount e)
                || isUnconfirmed (readField dfCounterpartyName e)
           )


evidenceStatus :: Evidence -> EvidenceStatus
evidenceStatus = storedEvidenceStatus
