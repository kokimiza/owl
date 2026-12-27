-- | 明細の取込を当てる試験の道具。
module Support.StatementSteps
    ( profileOf
    , importing
    , importingAs
    , rowOf
    , statementBase
    )
where

import Data.Text (Text)
import Data.Time.Clock (UTCTime (..))

import Data.Text qualified as T

import Domain.Book
import Domain.Book.Step
import Domain.Ingestion
import Domain.Shared.Actor (declaredUser)
import Support.Fixtures
import Support.Stepping

import Domain.Evidence qualified as Evidence


profileOf :: Maybe Column -> ProfileInput
profileOf balance =
    ProfileInput
        Utf8
        ','
        1
        (Named "日付", YmdSlash)
        (Signed (Named "金額"))
        (AmountFormat True Minus)
        [Named "摘要"]
        Nothing
        Nothing
        balance


-- | 摘要・日付・残高・金額。
rowOf :: Text -> Text -> Text -> RawRow
rowOf text balance amount = RawRow [text, "2027/02/10", balance, amount]


-- | 番号と中身の違うファイルを取り込む操作。行の識別子は、番号の百倍から順に振る。
importing :: BookState -> Int -> [RawRow] -> BookCommand
importing state n = importingAs "bank" n state n


-- | 読み方・ファイルの番号・識別子の番号を指定して取り込む操作。
importingAs :: Text -> Int -> BookState -> Int -> [RawRow] -> BookCommand
importingAs profile file state n rows =
    WriteIngestion
        ( ImportStatement
            (mkId (700 + n))
            (mkId (750 + n))
            Evidence.EvidenceInput {
                Evidence.eiArtifact = mkId (780 + n)
                , Evidence.eiHash =
                    assured (either (const Nothing) Just (Evidence.mkContentHash (T.replicate 64 (T.pack (show file)))))
                , Evidence.eiSize = 30
                , Evidence.eiMediaType = "text/csv"
                , Evidence.eiOriginalName = "statement.csv"
                , Evidence.eiAcquisition =
                    Evidence.Acquisition
                        Evidence.WebDownload
                        (UTCTime (day 2027 2 1) 0)
                        (declaredUser "owner")
                        Nothing
                        Nothing
                , Evidence.eiKind = Evidence.BankStatement
                , Evidence.eiCounterparty = Nothing
                , Evidence.eiNote = Nothing
                }
            (ProfileRef profile 1)
            (accountOf state "1012")
            Nothing
            ["摘要", "日付", "残高", "金額"]
            (zip (map mkId [n * 100 + 1000 ..]) rows)
        )


-- | 残高のある読み方と、ない読み方、確定した事実が二つある帳簿。記録の番号は 1。
statementBase :: BookState -> Either Refusal (Judged Int)
statementBase created =
    put
        empty'
        ( 1
        , []
        , decided
            empty'
            [ WriteIngestion (DefineImportProfile "bank" (profileOf (Just (Named "残高"))))
            , WriteIngestion (DefineImportProfile "plain" (profileOf Nothing))
            , recordFact 50
            , recordFact 51
            ]
        )
    where
        empty' = nothingJudged {judgedBook = created}
