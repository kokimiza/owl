-- | 帳簿の操作を順に当てて作る帳簿と、普通預金の売上（点検のテスト用）。
module Support.RecordedBook (headOffice, recorded, sale) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)

import Domain.Book
import Domain.Shared.Money (Currency (JPY))
import Support.AppFixtures (dummyFounder)
import Support.Fixtures
import Support.LedgerFixtures (draft, eid, line)

import Domain.Book.Account qualified as A
import Domain.Ledger.Journal qualified as J
import Domain.Master.Office qualified as O


headOffice :: O.OfficeId
headOffice = mkId 900


begin :: BookCommand
begin =
    CreateBook
        (mkId 1000)
        (BookInput "OWL帳簿" (Entity "事業主" SoleProprietor) JPY "Asia/Tokyo")
        headOffice
        (O.OfficeInput "本店" (O.OfficeAddress Nothing ("東京都千代田区千代田1-1" :| [])) (day 2027 1 1))
        (day 2027 1 1)
        (day 2027 12 31)
        (map mkId [1000 ..])
        (mkId 800)
        dummyFounder


-- | 科目表の ID が要るので、作ったばかりの帳簿からコマンドを組み立てる。
recorded :: ((A.AccountCode -> A.AccountId) -> [BookCommand]) -> IO BookState
recorded commands = do
    created <- run emptyBookState begin
    let
        accountOf code = maybe (mkId 0) A.accountId (A.findAccountByCode code (bookChart created))
    foldl' (\state command -> state >>= (`run` command)) (pure created) (commands accountOf)
    where
        run state command = foldl' applyEvent state <$> expectRight (show command) (decide command state)


-- | 普通預金の売上を確定する。預金の明細は1行目。
sale
    :: Int -> Day -> (J.LineInput -> J.LineInput) -> (A.AccountCode -> A.AccountId) -> [BookCommand]
sale n on change accountOf =
    [ WriteJournal
        ( J.CreateDraft
            (eid n)
            (draft on "売上" [change (line (accountOf "1012") A.Debit 1000), line (accountOf "4001") A.Credit 1000])
        )
    , WriteJournal (J.Post (eid n) [])
    ]
