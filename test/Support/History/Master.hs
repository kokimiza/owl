-- | 科目・補助科目・拠点・取引先・仕訳辞書の Tx。取引先を返す。
module Support.History.Master
    ( masterSteps
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)

import Application.Command.Book.ChangeBookSetting (changeBookSetting)
import Application.Command.Book.CreateBook (createBook)
import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Chart.ChangeSubaccount (changeSubaccount)
import Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Application.Command.Chart.DeactivateSubaccount (deactivateSubaccount)
import Application.Command.Chart.MoveAccount (moveAccount)
import Application.Command.Chart.ReactivateAccount (reactivateAccount)
import Application.Command.Chart.ReactivateSubaccount (reactivateSubaccount)
import Application.Command.Chart.RenameAccount (renameAccount)
import Application.Command.Chart.SetSubaccountRequirement (setSubaccountRequirement)
import Application.Command.Master.ApplyJournalTemplate (applyJournalTemplate)
import Application.Command.Master.ChangeCounterparty (changeCounterparty)
import Application.Command.Master.ChangeJournalTemplate (changeJournalTemplate)
import Application.Command.Master.ChangeOffice (changeOffice)
import Application.Command.Master.CloseOffice (closeOffice)
import Application.Command.Master.DeactivateCounterparty (deactivateCounterparty)
import Application.Command.Master.DeactivateJournalTemplate (deactivateJournalTemplate)
import Application.Command.Master.ReactivateCounterparty (reactivateCounterparty)
import Application.Command.Master.ReactivateJournalTemplate (reactivateJournalTemplate)
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Command.Master.RegisterJournalTemplate (registerJournalTemplate)
import Application.Command.Master.RegisterOffice (registerOffice)
import Application.Port.Book.ChangeBookSetting
import Application.Port.Chart.AddAccount
import Application.Port.Chart.AddSubaccount
import Application.Port.Chart.ChangeSubaccount
import Application.Port.Chart.DeactivateAccount
import Application.Port.Chart.DeactivateSubaccount
import Application.Port.Chart.MoveAccount
import Application.Port.Chart.ReactivateAccount
import Application.Port.Chart.ReactivateSubaccount
import Application.Port.Chart.RenameAccount
import Application.Port.Chart.SetSubaccountRequirement
import Application.Port.Master.ApplyJournalTemplate
import Application.Port.Master.ChangeCounterparty
import Application.Port.Master.ChangeJournalTemplate
import Application.Port.Master.ChangeOffice
import Application.Port.Master.CloseOffice
import Application.Port.Master.DeactivateCounterparty
import Application.Port.Master.DeactivateJournalTemplate
import Application.Port.Master.ReactivateCounterparty
import Application.Port.Master.ReactivateJournalTemplate
import Application.Port.Master.RegisterCounterparty
import Application.Port.Master.RegisterJournalTemplate
import Application.Port.Master.RegisterOffice
import Application.Port.Resolve.Input
import Domain.Book.Account (Side (..))
import Support.AppFixtures (createRequest, primaryOffice, supplierRequest, templateRequest)
import Support.History.Recorder


masterSteps :: Recorder -> IO Text
masterSteps r = do
    _ <- commit r "create book" \e s -> createBook e s createRequest
    _ <- commit r "rename book" \e s ->
        changeBookSetting e s (ChangeBookSettingRequest (RenameBookTo "my-shop") "屋号の変更")

    -- 勘定科目・会計年度・方針
    _ <- commit r "add account" \e s ->
        addAccount e s (AddAccountRequest "5198" "臨時費" "51" True False False False)
    _ <- commit r "rename account" \e s ->
        renameAccount e s (RenameAccountRequest "5198" "5197" "臨時の費用" "名称の整理")
    _ <- commit r "move account" \e s -> moveAccount e s (MoveAccountRequest "5197" "53" "表示区分の見直し")
    _ <- commit r "deactivate account" \e s ->
        deactivateAccount e s (DeactivateAccountRequest "5197" "使用しない")
    _ <- commit r "reactivate account" \e s ->
        reactivateAccount e s (ReactivateAccountRequest "5197" "再び使用する")

    -- 補助科目（普通預金の口座別。必須にしてから任意に戻す）
    _ <- commit r "add subaccount" \e s -> addSubaccount e s (AddSubaccountRequest "1012" "01" "みずほ銀行")
    _ <- commit r "add second subaccount" \e s -> addSubaccount e s (AddSubaccountRequest "1012" "02" "三井住友銀行")
    _ <- commit r "change subaccount" \e s ->
        changeSubaccount e s (ChangeSubaccountRequest "1012" "02" "02" "三井住友銀行 本店" "名称の整理")
    _ <- commit r "require subaccount" \e s ->
        setSubaccountRequirement e s (SetSubaccountRequirementRequest "1012" True "口座別に管理")
    _ <- commit r "deactivate subaccount" \e s ->
        deactivateSubaccount e s (DeactivateSubaccountRequest "1012" "02" "解約")
    _ <- commit r "reactivate subaccount" \e s ->
        reactivateSubaccount e s (ReactivateSubaccountRequest "1012" "02" "再開")
    _ <- commit r "relax subaccount requirement" \e s ->
        setSubaccountRequirement e s (SetSubaccountRequirementRequest "1012" False "全体で管理")

    -- 拠点（主たる拠点の閉鎖は後継への切替と同じ Tx）
    branch <-
        responseOffice <$> commit r "register office" \e s ->
            registerOffice
                e
                s
                (RegisterOfficeRequest (OfficeRequest "大阪支店" Nothing "大阪府大阪市北区1-1" (fromGregorian 2027 4 1)))
    _ <- commit r "change office" \e s ->
        changeOffice
            e
            s
            ( ChangeOfficeRequest
                branch
                (OfficeRequest "大阪支店" (Just "530-0001") "大阪府大阪市北区梅田1-1" (fromGregorian 2027 4 1))
                "移転"
            )
    _ <- commit r "close primary office" \e s ->
        closeOffice
            e
            s
            (CloseOfficeRequest (primaryOffice s) (fromGregorian 2027 9 30) (Just branch) "本店の移転")

    -- 取引先（無効化は削除ではない）
    supplier <-
        responseCounterparty <$> commit r "register counterparty" \e s ->
            registerCounterparty e s (RegisterCounterpartyRequest supplierRequest)
    _ <- commit r "change counterparty" \e s ->
        changeCounterparty
            e
            s
            (ChangeCounterpartyRequest supplier supplierRequest {cpKana = Nothing} "フリガナの誤り")
    _ <- commit r "deactivate counterparty" \e s ->
        deactivateCounterparty e s (DeactivateCounterpartyRequest supplier "取引停止")
    _ <- commit r "reactivate counterparty" \e s ->
        reactivateCounterparty e s (ReactivateCounterpartyRequest supplier "取引再開")

    -- 仕訳辞書（登録・変更・使用停止・再開・下書きへの展開。展開では確定しない）
    template <-
        responseJournalTemplate <$> commit r "register journal template" \e s ->
            registerJournalTemplate
                e
                s
                ( RegisterJournalTemplateRequest
                    templateRequest {
                        jtrLines =
                            TemplateLineRequest "5110" Nothing (Just supplier) Debit Nothing
                                :| [TemplateLineRequest "1012" (Just "01") Nothing Credit Nothing]
                        }
                )
    _ <- commit r "change journal template" \e s ->
        changeJournalTemplate
            e
            s
            ( ChangeJournalTemplateRequest
                template
                templateRequest {
                    jtrName = "消耗品の購入（改）"
                    , jtrLines =
                        TemplateLineRequest "5110" Nothing (Just supplier) Debit Nothing
                            :| [TemplateLineRequest "1012" (Just "01") Nothing Credit Nothing]
                    }
                "名称の整理"
            )
    _ <- commit r "apply journal template" \e s ->
        applyJournalTemplate
            e
            s
            ( ApplyJournalTemplateRequest
                template
                (fromGregorian 2027 4 5)
                Nothing
                [(1, 3000), (2, 3000)]
                "辞書から手入力"
            )
    _ <- commit r "deactivate journal template" \e s ->
        deactivateJournalTemplate e s (DeactivateJournalTemplateRequest template "使わない")
    _ <- commit r "reactivate journal template" \e s ->
        reactivateJournalTemplate e s (ReactivateJournalTemplateRequest template "また使う")
    pure supplier
