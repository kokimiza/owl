-- | 経済的事実の内容と、証憑のファイルの入力（Port）。
module Application.Port.Resolve.Input.Fact
    ( FactContentRequest (..)
    , resolveFactContent
    , EvidenceFileRequest (..)
    , resolveEvidenceInput
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference (resolveCounterparty)
import Application.Port.Resolve.Value (resolveAmount, resolveContentHash)
import Domain.Book (BookState, bookCounterparties)
import Domain.Evidence
    ( Acquisition (..)
    , AcquisitionMethod
    , ArtifactId
    , DocumentKind
    , EvidenceInput (..)
    , ScanInfo
    )
import Domain.Fact (FactContent (..), FactDates, FactKind)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Money (toMoney)


-- | 経済的事実の内容。金額は機能通貨の正の整数で、取引の向きは種類で表す。
data FactContentRequest = FactContentRequest {
    fcKind :: FactKind
    , fcDates :: FactDates
    , fcDescription :: Text
    , fcCounterparty :: Maybe Text
    -- ^ 取引先の短縮 ID（@CP-@）
    , fcAmount :: Integer
    , fcItems :: [Text]
    , fcContract :: Maybe Text
    }
    deriving stock (Eq, Show)


resolveFactContent :: BookState -> FactContentRequest -> Resolving FactContent
resolveFactContent state request =
    ( \money party ->
        FactContent {
            kind = fcKind request
            , dates = fcDates request
            , description = fcDescription request
            , counterparty = party
            , amount = toMoney money
            , items = fcItems request
            , contract = fcContract request
            }
    )
        <$> resolved (resolveAmount (fcAmount request))
        <*> traverse (resolved . resolveCounterparty (bookCounterparties state)) (fcCounterparty request)


-- | 証憑のファイル。内容ハッシュ・大きさ・種類は Infrastructure がファイルから求めて渡す。
data EvidenceFileRequest = EvidenceFileRequest {
    efHash :: Text
    , efSize :: Integer
    , efMediaType :: Text
    , efOriginalName :: Text
    , efKind :: DocumentKind
    , efMethod :: AcquisitionMethod
    , efSource :: Maybe Text
    -- ^ 取得元（送信者・URL など）
    , efNote :: Maybe Text
    , efScan :: Maybe ScanInfo
    -- ^ スキャナ保存の読み取り情報（スキャンした紙のときだけ）
    }
    deriving stock (Eq, Show)


-- | 原本の識別子と、取得した主体・日時（記録する主体と日時）を添えて、取得した原本にする。
resolveEvidenceInput
    :: ArtifactId -> Actor -> UTCTime -> EvidenceFileRequest -> Resolving EvidenceInput
resolveEvidenceInput artifact actor at request =
    ( \hash ->
        EvidenceInput {
            eiArtifact = artifact
            , eiHash = hash
            , eiSize = efSize request
            , eiMediaType = efMediaType request
            , eiOriginalName = efOriginalName request
            , eiAcquisition = Acquisition (efMethod request) at actor (efSource request) (efScan request)
            , eiKind = efKind request
            , eiCounterparty = Nothing
            , eiNote = efNote request
            }
    )
        <$> resolved (resolveContentHash (efHash request))
