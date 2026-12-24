{-# LANGUAGE TemplateHaskell #-}

{- | 文言：起動の引数の誤り（UX-019）。オプションの名前は言語によらない。
文言の正本は @messages/launch/@ の JSON 定義。
-}
module Interface.Catalog.Launch
    ( launchErrorText
    , usageText
    , deviceUnusableText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)
import Interface.Cli (Command (..), LaunchError (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/launch"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


launchErrorText :: Language -> LaunchError -> Text
launchErrorText lang = \case
    UnknownCommand command -> errorUnknownCommand locale (T.pack command)
    UnknownOption option -> errorUnknownOption locale (T.pack option)
    UnusedOption option -> errorUnusedOption locale (T.pack option)
    DuplicateOption option -> errorDuplicateOption locale (T.pack option)
    MissingValue option -> errorMissingValue locale (T.pack option)
    ExtraArgument arg -> errorExtraArgument locale (T.pack arg)
    ConflictingOptions -> errorConflictingOptions locale
    BadAddress addr -> errorBadAddress locale addr
    CommandUsage command -> errorCommandUsage locale (commandUsage command)
    where
        locale = localeOf lang


usageText :: Language -> Text
usageText lang = usageHeading locale <> commands
    where
        locale = localeOf lang
        commands = T.concat ["\n       " <> commandUsage c | c <- [minBound .. maxBound]]


-- | この端末の Peer ID のファイルを読めない・作れない（9.9）。作り直すと他の端末から別の端末に見えるので、黙って作り直さない。
deviceUnusableText :: Language -> FilePath -> Text
deviceUnusableText lang path = deviceUnusable (localeOf lang) (T.pack path)


-- | サブコマンドの書き方（語とオプションは言語によらない）。
commandUsage :: Command -> Text
commandUsage = \case
    Evidence ->
        "owl evidence list [CONDITIONS as in owl find] | show EVD | add FILE --electronic --date DATE --amount JPY --counterparty NAME [--kind invoice|receipt|credit-note|debit-note|delivery-note|contract|purchase-order|bank-statement|card-statement|payment-notice|other:TEXT] | search [--date DATE | --from DATE --to DATE] [--amount JPY | --min JPY --max JPY] [--counterparty NAME] [--disk DIR] [--book DIR] | fetch ID [--from PEER] [--dial ADDR]... [--disk DIR] [--book DIR] | link EVD SUBJECT [--note TEXT] | unlink LINK --reason REASON | supersede OLD NEW --reason REASON | withdraw EVD --reason REASON | waive SUBJECT --not-required|--unobtainable|--not-yet|--lost|--legal-exception RULE@VERSION --reason REASON | revoke-waiver WAIVER --reason REASON | counterparty EVD [--counterparty CP] --reason REASON | confirm-fields EVD [--date DATE] [--issued DATE] [--amount JPY] [--counterparty NAME] [--issuer NAME] [--recipient NAME] [--registration T...] [--content TEXT] [--tax RATE:BASE:TAX]..."
    Storage ->
        "owl storage show STO | locate EVD | add local|external DIR | add nas DIR --server HOST --share NAME [--protocol smb|nfs] | add s3 --endpoint URL --bucket NAME [--region REGION] [--prefix PREFIX] | list | verify [--evidence ID] [--storage ID] [--disk DIR] | scan --storage ID --disk DIR [--force] | put --evidence ID --storage ID [--disk DIR] [--book DIR]"
    Compliance ->
        "owl compliance status [--evidence EVD | --period PERIOD] | retention [EVD] | rules [--show RULE] | reassess [--evidence EVD] | classify EVD --as electronic|scanner|book|document|reference --reason REASON | oblige EVD --period PERIOD --category statutory-books|other-books|financial-statements|cash-documents|other-documents|related-party [--base-day DATE] [--deduction yes|no] [--loss-year yes|no] | recalculate OBL --reason REASON | release OBL --reason REASON | measure EVD --measure timestamp-received|timestamp-applied|correction-history|specified-system|other:TEXT|regulation [--regulation EVD] [--obligation OBL] --detail TEXT | practice PERIOD --search function|sales-threshold|paper-output|grace|other:TEXT [--answer CONDITION=yes|no]... | export --from DATE --to DATE --out NEW_DIR [--disk DIR] [--book DIR]"
    Redact ->
        "owl redact ID [--book DIR] | redact TX --value N[,N]... --reason REASON [--yes] [--book DIR] | redact EVD --original --reason REASON [--yes] [--disk DIR] [--book DIR]"
    Cache -> "owl cache rebuild [--book DIR]"
    Serve -> "owl serve [--listen ADDR] [--dial ADDR]... [--book DIR]"
    Sync ->
        "owl sync start [--listen ADDR] [--dial ADDR]... [--book DIR] | stop [--book DIR] | status [--book DIR] | conflicts [--book DIR] | resolve --keep TIP --reason REASON [--book DIR] | quarantine [--discard ID [--force]] [--book DIR]"
    Explore -> "owl explore TEXT [--limit N] [--book DIR]"
    Trace -> "owl trace ID [--up | --down] [--book DIR]"
    Graph ->
        "owl graph ID [--depth N] [--limit N] [--up | --down] [--as-of DATE | --at TX] [--relations evidenced-by,clears,...] [--kinds journal,evidence,...] [--period YYYY-MM|YYYY] [--book DIR]"
    Explain ->
        "owl explain ID | balance ACCOUNT [--as-of DATE] | figure REPORT FIGURE-KEY [--book DIR]"
    Log -> "owl log [ID] [--book DIR]"
    Label -> "owl label NAME [TX] | list [--book DIR]"
    Diff -> "owl diff A [B] [--as-of DATE] [--book DIR]"
    Export ->
        "owl export journal|report [REPORT]|trace [ID]|all|inspection|hledger|beancount|advisor [blue-return|income-expense|consumption-tax|corporate-statements|account-breakdown|business-overview] [--format csv|json|text|hledger|beancount] [--out NEW_FILE] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--counterparty CP] [--book DIR]"
    Contract ->
        "owl contract list | show ID | add --title TITLE --from DATE [--kind lease|subscription|insurance|loan|service|other] [--counterparty ID] [--to DATE] [--renewal none|manual|auto --renewal-months N] [--notice-days N] [--amount JPY --cycle-months N --first-payment DATE] [--note TEXT] | change ID (same options as add) --reason REASON | terminate ID --on DATE --reason REASON | link-evidence ID EVIDENCE --reason REASON | unlink-evidence ID EVIDENCE --reason REASON [--book DIR]"
    DeadlinesCommand ->
        "owl deadlines [--from DATE --to DATE] [--all] | complete KEY [--on DATE] [--note TEXT] | reopen KEY --reason REASON | adopt-rules [--rules DIR] [--book DIR]"
    Close -> "owl close YYYY-MM | --year FY [--dry-run] [--ack CHECK=REASON]... [--book DIR]"
    Period -> "owl period list | add-year --from DATE --to DATE | reopen CLOSE --reason REASON [--book DIR]"
    AssetCommand ->
        "owl asset list | show RES | schedule RES | register NAME --acquired DATE [--available DATE] [--serial TEXT] [--fact EVT]... | available RES --date DATE --reason REASON | establish RES --recognition DEC --asset-account ACC --accumulated-account ACC --expense-account ACC --cost JPY --life-months N --residual JPY --reason REASON | revise RES --from DATE --life-months N --residual JPY --reason REASON | depreciate YYYY-MM --date DATE [--draft] | dispose RES --fact EVT --date DATE --proceeds JPY --cash-account ACC --gain-account ACC --loss-account ACC --reason REASON [--draft] [--book DIR]"
    Report ->
        "owl report tb|bs|pl|journal|ledger ACCOUNT [--period PERIOD | --from DATE --to DATE | --as-of DATE] [--at TX] [--include-drafts] | list | show RPT | finalize tb|bs|pl --as-of DATE | --from DATE --to DATE [--include-drafts] [--title TEXT] [--note TEXT]... | approve RPT --date DATE | issue RPT --date DATE --channel publication|submission|delivery --recipient NAME [--ref TEXT] [--note TEXT] | restate RPT --decision DEC... | retro RPT --policy NAME@V --decision DEC... | reclassify RPT --reason REASON [--title TEXT] [--note TEXT]... [--book DIR]"
    Clear ->
        "owl clear ACCOUNT --date DATE --to ORIGIN-LINE:RESOLVING-LINE=JPY... [--memo TEXT] | cancel CLR --reason REASON | correct CLR ACCOUNT --date DATE --to ...  --reason REASON [--book DIR]"
    Reconcile ->
        "owl reconcile list | show REC | start ACCOUNT --from DATE --until DATE [--import IMP]... [--balance JPY --balance-date DATE --balance-evidence EVD] [--replaces REC] | pair REC OBS LINE [--reason REASON] | unpair REC OBS --reason REASON | justify REC ITEM --kind timing|external|other --reason REASON | confirm REC [--book DIR]"
    TaxpayerCommand ->
        "owl taxpayer show | history | register --legal-name NAME [--business-name NAME] | profile add|correct PERIOD --from DATE --to DATE --type individual|corporation --filing blue|white --consumption-tax taxable|exempt [--invoice T0000000000000 --invoice-on DATE] --fiscal-year FY --rules VERSION [--base-taxable-sales JPY] [--base-sales JPY] [--extension MONTHS] [--reason REASON] | method select PERIOD general|simplified|two-tenths|three-tenths [--answer CONDITION=yes|no]... [--applied-on DATE] [--election EVD] [--book DIR]"
    Event ->
        "owl event list [CONDITIONS as in owl find | --known-at DATE] | show EVT | confirm EVT | discard EVT | retract EVT --reason REASON [--known-on DATE] | link EVT EVT --kind settles|returns|refunds|related|modifies [--amount JPY] | unlink LINK --reason REASON | edit EVT CONTENT | revise EVT --correct|--add-info CONTENT --reason REASON [--known-on DATE] (CONTENT: --kind KIND --date DATE --desc TEXT --amount JPY [--counterparty CP] [--contracted|--invoiced|--settled|--available DATE] [--item TEXT]... [--contract CON]) [--book DIR]"
    Match ->
        "owl match [OBS] | confirm OBS EVT --reason REASON | reject OBS EVT --reason REASON | duplicate OBS ORIGINAL --reason REASON | ignore OBS --reason REASON | unresolve OBS --reason REASON [--book DIR]"
    Journal ->
        "owl journal list [CONDITIONS as in owl find] | show JE | new --date DATE --desc TEXT --line ACCOUNT[:SUB]:dr|cr:JPY[:CP[:DUE]]... --reason REASON | edit JE --date DATE --desc TEXT | add-line JE --line LINE | edit-line JE/N --line LINE | remove-line JE/N | discard JE [--book DIR]"
    Opening ->
        "owl opening --date DATE --line ACCOUNT[:SUB]:dr|cr:JPY[:CP[:DUE]]... --reason REASON [--desc TEXT] [--book DIR]"
    Post -> "owl post JE [--ack-duplicate JE]... | --all-valid [--period YYYY-MM] [--book DIR]"
    Reverse -> "owl reverse JE --date DATE --reason REASON [--cascade] [--book DIR]"
    Decide ->
        "owl decide confirm DEC [--desc TEXT [--post]] | withdraw DEC --reason REASON | new SUBJECT... DECISION [--propose] | supersede DEC SUBJECT... DECISION --because REASON (DECISION: --kind recognition|non-recognition|measurement|classification|estimate|settlement --treatment T --date DATE (--line LINE... --desc TEXT [--post] [--correct JE|--adjust JE] | --no-posting [--why TEXT]) [--reason REASON] [--change estimate|presentation|policy:NAME@V|error:DEC,DEC] [--basis NAME=VALUE]... [--effect FY:ACCOUNT:JPY]... [--impracticable FY=REASON] [--manual]) [--book DIR]"
    Assess ->
        "owl assess confirm ASM | withdraw ASM --reason REASON | error SUBJECT... --existed A --obtainable A --reasonable A --conclusion prior|current|not-error [--known-on DATE] | materiality ASM... [--other ASM]... [--measure NAME:MISSTATEMENT:BENCHMARK:AMOUNT]... [--factor KIND:yes|no:NOTE]... --conclusion material|not-material | supersede ASM error|materiality ... --because REASON (common: --reason REASON [--standard ias8]...; A: yes|no|undetermined:REASON) [--book DIR]"
    Add ->
        "owl add KIND --date DATE --desc TEXT --line LINE... --treatment TREATMENT --reason REASON [--counterparty CP] [--evidence EVD]... [--clear TARGET]... [--decision-reason REASON] [--draft] [--book DIR]"
    ShowCommand -> "owl show ID [--book DIR]"
    PolicyCommand ->
        "owl policy list | show NAME@V | adopt --from DATE [--retrospective] [--rounding down|up|half-up|half-even] [--threshold JPY] --reason REASON [--book DIR]"
    BookCommand ->
        "owl book rename NAME | entity NAME --kind KIND | currency CODE | time-zone ZONE --reason REASON [--book DIR]"
    AccountCommand ->
        "owl account list|tree [--element asset|liability|equity|income|expense] | show CODE | balance CODE [--as-of DATE] [--subaccount SUB | --all-subaccounts] | subaccount list CODE | subaccount show SUB | add CODE NAME --parent CODE [--summary] [--contra] [--open-item] [--reconcilable] | rename CODE NEW-CODE NEW-NAME --reason REASON | move CODE PARENT --reason REASON | deactivate|reactivate CODE --reason REASON | subaccount add ACCOUNT CODE NAME | subaccount change ACCOUNT CODE NEW-CODE NEW-NAME --reason REASON | subaccount deactivate|reactivate ACCOUNT CODE --reason REASON | subaccount-requirement ACCOUNT required|optional --reason REASON [--book DIR]"
    Master ->
        "owl master list accounts|office|counterparty|template | office|counterparty|template list | office|counterparty|template show ID | office add OFFICE | office change OFF OFFICE --reason REASON | office set-primary OFF --reason REASON | office close OFF --date DATE [--successor OFF] --reason REASON | counterparty add PARTY | counterparty change CP PARTY --reason REASON | counterparty deactivate|reactivate CP --reason REASON | template add TEMPLATE | template change TPL TEMPLATE --reason REASON | template deactivate|reactivate TPL --reason REASON | template apply TPL --date DATE [--desc TEXT] [--amount LINE-NO=JPY]... --reason REASON (OFFICE: --name NAME --address ADDRESS --opened-on DATE [--postal CODE]; PARTY: --name NAME --role customer|supplier|other... [--kana TEXT] [--registration T...] [--terms TEXT] [--invoice-checked DATE]; TEMPLATE: --name NAME --desc TEXT [--term TEXT]... --line ACCOUNT[:SUB]:dr|cr[:JPY[:CP]]...) [--book DIR]"
    Amend ->
        "owl amend JE --method correct|adjust DECISION (as in owl decide new) | EVT --correct|--add-info CONTENT --reason REASON (as in owl event revise) | DEC SUBJECT... DECISION --because REASON (as in owl decide supersede) | CLR ACCOUNT --date DATE --to ... --reason REASON (as in owl clear correct) | OBS EVT --reason REASON [--book DIR]"
    Import ->
        "owl import list | show IMP | FILE --profile NAME[@VERSION] --account CODE [--from DATE --to DATE] | profile NAME --date COL [--date-format ymd-slash|ymd-hyphen] (--amount COL | --in COL --out COL) --description COL... [--counterparty COL] [--reference COL] [--balance COL] [--encoding utf-8|cp932] [--delimiter C] [--header-rows N] [--plain-amounts] [--negative minus|triangle|parentheses] [--book DIR]"
    Find ->
        "owl find [--kind evidence|observation|event|policy|assessment|decision|journal|clearing|reconciliation|asset|import|account|subaccount|close|report|office|counterparty|template]... [--date DATE | --from DATE --to DATE] [--amount JPY] [--account ACCOUNT] [--counterparty CP] [--text TEXT] [--book DIR]"
    Review -> "owl review [--book DIR]"
    Items ->
        "owl items [--account ACCOUNT] [--counterparty CP] [--overdue] [--all] [--as-of DATE] [--at TX] [--book DIR]"
    Check -> "owl check [--book DIR]"
    Status -> "owl status [--period YYYY-MM] [--book DIR]"
    Doctor -> "owl doctor [--book DIR]"
    Unlock -> "owl unlock --force [--book DIR]"
    Backup -> "owl backup DEST [--book DIR] [--with-originals] | owl backup verify PATH"
    Restore -> "owl restore BACKUP DIR"
    Init ->
        "owl init DIR --name NAME --entity ENTITY --fy-start DATE --office-name NAME --office-address ADDRESS --office-opened-on DATE"
    Migrate -> "owl migrate --to 2 [--dry-run] [--book DIR]"
    Recover -> "owl peer recover [--book DIR]"
    RotateKeys -> "owl peer rotate-keys [--book DIR]"
    Actor ->
        "owl actor setup NAME [--passkey] [--label LABEL] [--require-approval] | invite NAME [--role owner|member] | invite --passkey-for ACTOR | join CODE [--label LABEL] | list | show [ACTOR] | role ACTOR owner|member | retire ACTOR --reason REASON | passkey revoke ACTOR LABEL --reason REASON | policy require|optional [--book DIR]"
    SignIn -> "owl signin [ACTOR] [--book DIR] | owl signout [--book DIR] | owl whoami [--book DIR]"
    Peer ->
        "owl peer invite [--listen ADDR] [--address ADDR] [--role owner|bookkeeper|viewer] [--book DIR] | join CODE [--book DIR] | list [--book DIR] | show [PEER] [--book DIR] | role PEER owner|bookkeeper|viewer [--book DIR] | revoke PEER --reason REASON [--book DIR]"
