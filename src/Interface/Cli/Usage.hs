{- | コマンドの書き方（設計書 11.2）。一つの書き方を一行にする。語とオプションは言語によらない。

記法：大文字は値、@[…]@ は省ける、@(… | …)@ はどれか一つ、@a|b@ はどちらかの語、@...@ は繰り返せる。
ここに書いたすべての書き方を引数の読み方が受け付けることは、テスト（@Interface.Cli.UsageSpec@）が確かめる。
-}
module Interface.Cli.Usage
    ( commandForms
    , usageTerms
    )
where

import Data.Text (Text)

import Interface.Cli (Command (..))


-- | コマンドの書き方。どのコマンドも（@owl restore@・@owl init@ などを除き）末尾に @[--book DIR]@ を取る。
commandForms :: Command -> [Text]
commandForms = \case
    Evidence ->
        [ "owl evidence list [CONDITIONS] [--book DIR]"
        , "owl evidence show EVD [--book DIR]"
        , "owl evidence add FILE --electronic --date DATE --amount JPY --counterparty NAME [--kind invoice|receipt|credit-note|debit-note|delivery-note|contract|purchase-order|bank-statement|card-statement|payment-notice|other:TEXT] [--book DIR]"
        , "owl evidence search [--date DATE | --from DATE --to DATE] [--amount JPY | --min JPY --max JPY] [--counterparty NAME] [--book DIR]"
        , "owl evidence fetch ID [--from PEER] [--dial ADDR]... [--disk DIR] [--book DIR]"
        , "owl evidence link EVD SUBJECT [--note TEXT] [--book DIR]"
        , "owl evidence unlink LINK --reason REASON [--book DIR]"
        , "owl evidence supersede OLD NEW --reason REASON [--book DIR]"
        , "owl evidence withdraw EVD --reason REASON [--book DIR]"
        , "owl evidence waive SUBJECT (--not-required | --unobtainable | --not-yet | --lost | --legal-exception RULE@VERSION) --reason REASON [--book DIR]"
        , "owl evidence revoke-waiver WAIVER --reason REASON [--book DIR]"
        , "owl evidence counterparty EVD [--counterparty CP] --reason REASON [--book DIR]"
        , "owl evidence confirm-fields EVD [--date DATE] [--issued DATE] [--amount JPY] [--counterparty NAME] [--issuer NAME] [--recipient NAME] [--registration NUMBER] [--content TEXT] [--tax RATE:BASE:TAX]... [--book DIR]"
        ]
    Storage ->
        [ "owl storage show STO [--book DIR]"
        , "owl storage locate EVD [--book DIR]"
        , "owl storage add local|external DIR [--book DIR]"
        , "owl storage add nas DIR --server HOST --share NAME [--protocol smb|nfs] [--book DIR]"
        , "owl storage add s3 --endpoint URL --bucket NAME [--region REGION] [--prefix PREFIX] [--book DIR]"
        , "owl storage list [--book DIR]"
        , "owl storage verify [--evidence ID] [--storage ID] [--disk DIR] [--book DIR]"
        , "owl storage scan --storage ID --disk DIR [--force] [--book DIR]"
        , "owl storage put --evidence ID --storage ID [--disk DIR] [--book DIR]"
        ]
    Compliance ->
        [ "owl compliance status [--evidence EVD | --period PERIOD] [--book DIR]"
        , "owl compliance retention [EVD] [--book DIR]"
        , "owl compliance rules [--show RULE] [--book DIR]"
        , "owl compliance reassess [--evidence EVD] [--book DIR]"
        , "owl compliance classify EVD --as electronic|scanner|book|document|reference --reason REASON [--book DIR]"
        , "owl compliance oblige EVD --period PERIOD --category statutory-books|other-books|financial-statements|cash-documents|other-documents|related-party [--base-day DATE] [--deduction yes|no] [--loss-year yes|no] [--book DIR]"
        , "owl compliance recalculate OBL --reason REASON [--book DIR]"
        , "owl compliance release OBL --reason REASON [--book DIR]"
        , "owl compliance measure EVD (--measure timestamp-received|timestamp-applied|correction-history|specified-system|other:TEXT | --measure regulation --regulation EVD) [--obligation OBL] --detail TEXT [--book DIR]"
        , "owl compliance practice PERIOD --search function|sales-threshold|paper-output|grace|other:TEXT [--answer CONDITION=yes|no]... [--book DIR]"
        , "owl compliance export --from DATE --to DATE --out NEW_DIR [--disk DIR] [--book DIR]"
        ]
    Redact ->
        [ "owl redact ID [--book DIR]"
        , "owl redact TX --value N[,N] --reason REASON [--yes] [--book DIR]"
        , "owl redact --pending [--book DIR]"
        , "owl redact EVD --original --reason REASON [--yes] [--disk DIR] [--book DIR]"
        ]
    Serve ->
        [ "owl serve [--listen ADDR] [--dial ADDR]... [--book DIR]"
        ]
    Sync ->
        [ "owl sync start [--listen ADDR] [--dial ADDR]... [--book DIR]"
        , "owl sync stop [--book DIR]"
        , "owl sync status [--book DIR]"
        , "owl sync conflicts [--book DIR]"
        , "owl sync resolve --keep TIP --reason REASON [--book DIR]"
        , "owl sync quarantine [--discard ID [--force]] [--book DIR]"
        ]
    Explore ->
        [ "owl explore TEXT [--limit N] [--book DIR]"
        ]
    Trace ->
        [ "owl trace ID [--up | --down] [--book DIR]"
        ]
    Graph ->
        [ "owl graph ID [--depth N] [--limit N] [--up | --down] [--as-of DATE | --at TX] [--relations RELATION[,RELATION]] [--kinds KIND[,KIND]] [--period YYYY-MM|YYYY] [--book DIR]"
        ]
    Explain ->
        [ "owl explain ID [--book DIR]"
        , "owl explain balance ACCOUNT [--as-of DATE] [--book DIR]"
        , "owl explain figure REPORT FIGURE-KEY [--book DIR]"
        ]
    Log ->
        [ "owl log [ID] [--book DIR]"
        ]
    Label ->
        [ "owl label NAME [TX] [--book DIR]"
        , "owl label list [--book DIR]"
        ]
    Diff ->
        [ "owl diff A [B] [--as-of DATE] [--book DIR]"
        ]
    Sandbox ->
        [ "owl sandbox new NAME [--from REFERENCE] [--book DIR]"
        , "owl sandbox list [--book DIR]"
        , "owl sandbox switch SBX|NAME [--book DIR]"
        , "owl sandbox leave [--book DIR]"
        , "owl sandbox diff [SBX|NAME] [--as-of DATE] [--book DIR]"
        , "owl sandbox discard SBX|NAME [--book DIR]"
        ]
    Export ->
        [ "owl export journal [--format csv|json] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--counterparty CP] [--out NEW_FILE] [--book DIR]"
        , "owl export report [RPT] [--format csv|json|text] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--out NEW_FILE] [--book DIR]"
        , "owl export trace [ID] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--out NEW_FILE] [--book DIR]"
        , "owl export all [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--out NEW_FILE] [--book DIR]"
        , "owl export inspection [--format json|text] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--out NEW_FILE] [--book DIR]"
        , "owl export hledger [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--out NEW_FILE] [--book DIR]"
        , "owl export beancount [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--out NEW_FILE] [--book DIR]"
        , "owl export advisor [blue-return|income-expense|consumption-tax|corporate-statements|account-breakdown|business-overview] [--format csv|json|text] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--out NEW_FILE] [--book DIR]"
        ]
    Contract ->
        [ "owl contract list [--book DIR]"
        , "owl contract show ID [--book DIR]"
        , "owl contract add TERMS [--book DIR]"
        , "owl contract change ID TERMS --reason REASON [--book DIR]"
        , "owl contract terminate ID --on DATE --reason REASON [--book DIR]"
        , "owl contract link-evidence ID EVIDENCE --reason REASON [--book DIR]"
        , "owl contract unlink-evidence ID EVIDENCE --reason REASON [--book DIR]"
        , "owl contract terms ID (--lent | --borrowed) --principal JPY --date DATE [--carried-in] --rate PERCENT --repay level:JPY|principal:JPY|maturity DUES (COUNTING --interest arrears|advance | --same-as ID) [--dry-run] [--book DIR]"
        , "owl contract amend ID --on DATE (--rate PERCENT | --repay level:JPY|principal:JPY|maturity | DUES | COUNTING) --reason REASON [--dry-run] [--book DIR]"
        , "owl contract prepay ID --on DATE --amount JPY (--keep-payment | --reduce-payment-to JPY) --pay-interest now|next-due --reason REASON [--dry-run] [--book DIR]"
        , "owl contract settle ID --payment N|start|prepay:N --on DATE --money ACCOUNT [--principal-account ACCOUNT] [--interest-account ACCOUNT] [--amount JPY] [--description TEXT] [--dry-run] [--book DIR]"
        , "owl contract settle ID --payment N|start|prepay:N --on DATE --money ACCOUNT (--fees JPY --fees-account ACCOUNT | --interest JPY --interest-account ACCOUNT | --principal JPY --principal-account ACCOUNT) (--as-contracted | --agreed TEXT) [--description TEXT] [--dry-run] [--book DIR]"
        , "owl contract match ID --payment N|start|prepay:N --entry JE [--dry-run] [--book DIR]"
        , "owl contract match ID --payment N|start|prepay:N --entry JE (--fees LINE=JPY | --interest LINE=JPY | --principal LINE=JPY) (--as-contracted | --agreed TEXT | --by-law) [--dry-run] [--book DIR]"
        , "owl contract unmatch ID --payment N|start|prepay:N --entry JE --reason REASON [--dry-run] [--book DIR]"
        , "owl contract accrue ID --through DATE --interest-account ACCOUNT --balance-account ACCOUNT [--reverse-on DATE] [--description TEXT] [--dry-run] [--book DIR]"
        , "owl contract state-schedule ID --evidence EVD --on DATE --file CSV [--dry-run] [--book DIR]"
        , "owl contract withdraw-schedule ID --number N --reason REASON [--dry-run] [--book DIR]"
        , "owl contract apportion ID (--prepaid | --received) --total JPY --from DATE --to DATE --by day|month|month-from-start|month-from-next --round down|up|half-up|half-even [--dry-run] [--book DIR]"
        , "owl contract end-apportionment ID --number N --on DATE --refund JPY --reason REASON [--dry-run] [--book DIR]"
        , "owl contract retract-apportionment ID --number N --reason REASON [--dry-run] [--book DIR]"
        ]
    Schedule ->
        [ "owl schedule [--as-of DATE] [--counterparty CP] [--book DIR]"
        , "owl schedule show CONTRACT [--as-of DATE] [--all | --compare | --payment N|DATE | --csv NEW_FILE] [--book DIR]"
        , "owl schedule apportionments [--as-of DATE] [--counterparty CP] [--book DIR]"
        , "owl schedule apportionment CONTRACT [--number N] [--as-of DATE] [--csv NEW_FILE] [--book DIR]"
        ]
    DeadlinesCommand ->
        [ "owl deadlines [--from DATE --to DATE] [--all] [--book DIR]"
        , "owl deadlines complete KEY [--on DATE] [--note TEXT] [--book DIR]"
        , "owl deadlines reopen KEY --reason REASON [--book DIR]"
        , "owl deadlines adopt-rules [--rules DIR] [--book DIR]"
        ]
    Close ->
        [ "owl close YYYY-MM [--dry-run] [--ack CHECK=REASON]... [--book DIR]"
        , "owl close --year FY [--dry-run] [--ack CHECK=REASON]... [--book DIR]"
        ]
    Period ->
        [ "owl period list [--book DIR]"
        , "owl period add-year --from DATE --to DATE [--book DIR]"
        , "owl period reopen CLOSE --reason REASON [--already-filed] [--book DIR]"
        ]
    AssetCommand ->
        [ "owl asset list [--book DIR]"
        , "owl asset show RES [--book DIR]"
        , "owl asset schedule RES [--book DIR]"
        , "owl asset register NAME --acquired DATE [--available DATE] [--serial TEXT] [--fact EVT]... [--book DIR]"
        , "owl asset available RES --date DATE --reason REASON [--book DIR]"
        , "owl asset establish RES --recognition DEC --asset-account ACC --accumulated-account ACC --expense-account ACC --cost JPY --life-months N --residual JPY --reason REASON [--book DIR]"
        , "owl asset revise RES --from DATE --life-months N --residual JPY --reason REASON [--book DIR]"
        , "owl asset depreciate YYYY-MM --date DATE [--draft] [--book DIR]"
        , "owl asset dispose RES --fact EVT --date DATE --proceeds JPY --cash-account ACC --gain-account ACC --loss-account ACC --reason REASON [--draft] [--book DIR]"
        ]
    Report ->
        [ "owl report tb [--period PERIOD | --from DATE --to DATE | --as-of DATE] [--at TX] [--include-drafts] [--book DIR]"
        , "owl report bs [--period PERIOD | --as-of DATE] [--at TX] [--include-drafts] [--book DIR]"
        , "owl report pl|journal [--period PERIOD | --from DATE --to DATE] [--at TX] [--include-drafts] [--book DIR]"
        , "owl report ledger ACCOUNT [--period PERIOD | --from DATE --to DATE | --as-of DATE] [--at TX] [--book DIR]"
        , "owl report list [--book DIR]"
        , "owl report show RPT [--book DIR]"
        , "owl report lineage RPT [--book DIR]"
        , "owl report subsequent RPT [--book DIR]"
        , "owl report finalize tb|bs|pl (--as-of DATE | --from DATE --to DATE) [--include-drafts] [--title TEXT] [--note TEXT]... [--book DIR]"
        , "owl report approve RPT --date DATE [--book DIR]"
        , "owl report issue RPT --date DATE --channel publication|submission|delivery --recipient NAME [--ref TEXT] [--note TEXT] [--book DIR]"
        , "owl report restate RPT --decision DEC... [--book DIR]"
        , "owl report retro RPT --policy NAME@V --decision DEC... [--book DIR]"
        , "owl report reclassify RPT --reason REASON [--title TEXT] [--note TEXT]... [--book DIR]"
        ]
    Clear ->
        [ "owl clear ACCOUNT --date DATE --to TARGET... [--memo TEXT] [--book DIR]"
        , "owl clear cancel CLR --reason REASON [--book DIR]"
        , "owl clear correct CLR ACCOUNT --date DATE --to TARGET... --reason REASON [--memo TEXT] [--book DIR]"
        ]
    Reconcile ->
        [ "owl reconcile list [--book DIR]"
        , "owl reconcile show REC [--book DIR]"
        , "owl reconcile start ACCOUNT --from DATE --until DATE [--import IMP]... [--balance JPY --balance-date DATE --balance-evidence EVD] [--replaces REC] [--book DIR]"
        , "owl reconcile pair REC OBS LINE [--reason REASON] [--book DIR]"
        , "owl reconcile unpair REC OBS --reason REASON [--book DIR]"
        , "owl reconcile justify REC ITEM --kind timing|external|other --reason REASON [--book DIR]"
        , "owl reconcile confirm REC [--book DIR]"
        ]
    Dim ->
        [ "owl dim [list] [--book DIR]"
        , "owl dim show AXIS --account ACCOUNT [--from DATE] [--to DATE] [--at TX] [--book DIR]"
        , "owl dim add NAME [--book DIR]"
        , "owl dim value add DIM --code CODE --name NAME --from DATE [--to DATE] [--book DIR]"
        , "owl dim value change DIM VALUE --code CODE [--name NAME] [--from DATE] [--to DATE | --no-end] --reason REASON [--book DIR]"
        , "owl dim value change DIM VALUE (--name NAME | --from DATE | --to DATE | --no-end) --reason REASON [--book DIR]"
        , "owl dim stop DIM --reason REASON [--book DIR]"
        , "owl dim require ACCOUNT AXIS required|optional|unused --reason REASON [--book DIR]"
        , "owl dim retag JE/N --office OFF [--dept DPT] [--dim DIM=VALUE]... [--clear DIM]... --reason REASON [--book DIR]"
        , "owl dim retag JE/N (--dept DPT | --dim DIM=VALUE | --clear AXIS) --reason REASON [--book DIR]"
        ]
    Dept ->
        [ "owl dept [tree] [--as-of DATE] [--book DIR]"
        , "owl dept show --account ACCOUNT [--from DATE] [--to DATE] [--restate DATE | --by-office] [--at TX] [--book DIR]"
        , "owl dept add --code CODE --name NAME --from DATE [--book DIR]"
        , "owl dept close DPT --on DATE --reason REASON [--book DIR]"
        , "owl dept hierarchy adopt --from DATE (--parent DPT=DPT... | --top DPT...) --reason REASON [--book DIR]"
        ]
    Recurring ->
        [ "owl recurring [--as-of DATE] [--book DIR]"
        , "owl recurring list [--as-of DATE] [--book DIR]"
        , "owl recurring show RCR [--as-of DATE] [--book DIR]"
        , "owl recurring add --desc TEXT --every month --day N|month-end --from DATE [--to DATE] (--line ACCOUNT[:SUB]:dr|cr[:JPY[:CP]]... | --template TPL) [--amount LINE-NO=JPY]... [--contract CT] [--book DIR]"
        , "owl recurring add --desc TEXT --every year --month N --day N|month-end --from DATE [--to DATE] (--line ACCOUNT[:SUB]:dr|cr[:JPY[:CP]]... | --template TPL) [--amount LINE-NO=JPY]... [--contract CT] [--book DIR]"
        , "owl recurring change-amount RCR --from DATE --amount LINE-NO=JPY... --reason REASON [--book DIR]"
        , "owl recurring stop RCR --from DATE --reason REASON [--book DIR]"
        , "owl recurring draft RCR --on DATE [--amount LINE-NO=JPY]... [--book DIR]"
        , "owl recurring draft --due [--through DATE] [--book DIR]"
        ]
    Reversal ->
        [ "owl reversal [--as-of DATE] [--book DIR]"
        , "owl reversal list [--as-of DATE] [--book DIR]"
        , "owl reversal draft JE [--book DIR]"
        , "owl reversal draft --due [--book DIR]"
        , "owl reversal withdraw JE --reason REASON [--book DIR]"
        ]
    Forecast ->
        [ "owl forecast [run|validate|settlement] [--as-of DATE] [--horizon N] [--trials N] [--seed N] [--floor JPY] [--book DIR]"
        ]
    TaxCommand ->
        [ "owl tax list [--book DIR]"
        , "owl tax show TAX [--book DIR]"
        , "owl tax assess SUBJECT --period PERIOD --category taxable|non-taxable|not-subject|export-exempt --rule RULE [--rate PERCENT] [--amount JPY] [--tax JPY] [--evidence EVD]... [--answer CONDITION=yes|no]... [--book DIR]"
        , "owl tax confirm JE/N --treatment standard-rated|reduced-food|reduced-newspaper|non-taxable|not-subject|export-exempt|unconfirmed [--rate PERCENT] [--price with-tax|without-tax|unconfirmed] [--tax JPY] [--registration NUMBER [--checked-on DATE] | --not-registered --checked-on DATE] --reason REASON [--book DIR]"
        , "owl tax confirm JE/N (--rate PERCENT | --price with-tax|without-tax|unconfirmed | --tax JPY | --registration NUMBER [--checked-on DATE] | --not-registered --checked-on DATE) --reason REASON [--book DIR]"
        , "owl tax returns [--book DIR]"
        , "owl tax return PERIOD --of income|consumption|corporate|resident|business|depreciable-asset --on DATE [--report RPT] [--book DIR]"
        , "owl tax return PERIOD --of income|consumption|corporate|resident|business|depreciable-asset --on DATE [--report RPT] --amends RTN [--by-authority] --reason REASON [--book DIR]"
        , "owl tax return withdraw RTN --reason REASON [--book DIR]"
        , "owl tax reassess TAX --category taxable|non-taxable|not-subject|export-exempt --rule RULE [--rate PERCENT] [--amount JPY] [--tax JPY] [--evidence EVD]... [--answer CONDITION=yes|no]... --reason REASON [--book DIR]"
        ]
    TaxpayerCommand ->
        [ "owl taxpayer show [--book DIR]"
        , "owl taxpayer history [--book DIR]"
        , "owl taxpayer register --legal-name NAME [--business-name NAME] [--book DIR]"
        , "owl taxpayer profile add PERIOD --from DATE --to DATE --type individual|corporation|non-business --filing blue|white|none --consumption-tax taxable|exempt|not-in-business [--invoice NUMBER --invoice-on DATE] --fiscal-year FY --rules VERSION [--base-taxable-sales JPY] [--base-sales JPY] [--extension MONTHS] [--book DIR]"
        , "owl taxpayer profile correct PERIOD --from DATE --to DATE --type individual|corporation|non-business --filing blue|white|none --consumption-tax taxable|exempt|not-in-business [--invoice NUMBER --invoice-on DATE] --fiscal-year FY --rules VERSION [--base-taxable-sales JPY] [--base-sales JPY] [--extension MONTHS] --reason REASON [--book DIR]"
        , "owl taxpayer method select PERIOD general|simplified|two-tenths|three-tenths [--answer CONDITION=yes|no]... [--applied-on DATE] [--election EVD] [--book DIR]"
        ]
    Event ->
        [ "owl event list [CONDITIONS] [--book DIR]"
        , "owl event list --known-at DATE [--book DIR]"
        , "owl event show EVT [--book DIR]"
        , "owl event confirm EVT [--book DIR]"
        , "owl event discard EVT [--book DIR]"
        , "owl event retract EVT --reason REASON [--known-on DATE] [--book DIR]"
        , "owl event link EVT EVT --kind settles|returns|refunds|related|modifies [--amount JPY] [--book DIR]"
        , "owl event unlink LINK --reason REASON [--book DIR]"
        , "owl event edit EVT CONTENT [--book DIR]"
        , "owl event revise EVT (--correct | --add-info) CONTENT --reason REASON [--known-on DATE] [--book DIR]"
        ]
    Match ->
        [ "owl match [OBS] [--book DIR]"
        , "owl match confirm OBS EVT --reason REASON [--book DIR]"
        , "owl match reject OBS EVT --reason REASON [--book DIR]"
        , "owl match duplicate OBS ORIGINAL --reason REASON [--book DIR]"
        , "owl match ignore OBS --reason REASON [--book DIR]"
        , "owl match unresolve OBS --reason REASON [--book DIR]"
        ]
    Journal ->
        [ "owl journal list [CONDITIONS] [--book DIR]"
        , "owl journal show JE [--book DIR]"
        , "owl journal new --date DATE --desc TEXT --line LINE... --reason REASON [--reverse-on next-year|next-period|DATE] [--book DIR]"
        , "owl journal edit JE --date DATE --desc TEXT [--book DIR]"
        , "owl journal add-line JE --line LINE [--book DIR]"
        , "owl journal edit-line JE/N --line LINE [--book DIR]"
        , "owl journal remove-line JE/N [--book DIR]"
        , "owl journal discard JE [--book DIR]"
        , "owl journal distinct JE JE... --reason REASON [--book DIR]"
        ]
    Opening ->
        [ "owl opening --date DATE --line LINE... --reason REASON [--desc TEXT] [--book DIR]"
        ]
    Post ->
        [ "owl post JE [--ack-duplicate JE... --reason REASON] [--book DIR]"
        , "owl post --all-valid [--period YYYY-MM] [--book DIR]"
        ]
    Reverse ->
        [ "owl reverse JE --date DATE --reason REASON [--cascade] [--book DIR]"
        ]
    Decide ->
        [ "owl decide confirm DEC [--desc TEXT [--post] [--reverse-on next-year|next-period|DATE]] [--book DIR]"
        , "owl decide withdraw DEC --reason REASON [--book DIR]"
        , "owl decide new SUBJECT... DECISION [--book DIR]"
        , "owl decide new SUBJECT... OUTLINE (--line LINE... | --no-posting [--why TEXT]) DETAILS --propose [--book DIR]"
        , "owl decide supersede DEC SUBJECT... DECISION --because REASON [--book DIR]"
        ]
    Assess ->
        [ "owl assess confirm ASM [--book DIR]"
        , "owl assess withdraw ASM --reason REASON [--book DIR]"
        , "owl assess error SUBJECT... --existed ANSWER --obtainable ANSWER --reasonable ANSWER --conclusion prior|current|not-error [--known-on DATE] --reason REASON [--standard conceptual-framework|ias1|ias8|ias16|ifrs15]... [--book DIR]"
        , "owl assess materiality ASM... [--other ASM]... [--measure NAME:MISSTATEMENT:BENCHMARK:AMOUNT]... [--factor KIND:yes|no:NOTE]... --conclusion material|not-material --reason REASON [--standard conceptual-framework|ias1|ias8|ias16|ifrs15]... [--book DIR]"
        , "owl assess supersede ASM error SUBJECT... --existed ANSWER --obtainable ANSWER --reasonable ANSWER --conclusion prior|current|not-error [--known-on DATE] --reason REASON [--standard conceptual-framework|ias1|ias8|ias16|ifrs15]... --because REASON [--book DIR]"
        , "owl assess supersede ASM materiality ASM... [--other ASM]... [--measure NAME:MISSTATEMENT:BENCHMARK:AMOUNT]... [--factor KIND:yes|no:NOTE]... --conclusion material|not-material --reason REASON [--standard conceptual-framework|ias1|ias8|ias16|ifrs15]... --because REASON [--book DIR]"
        ]
    Add ->
        [ "owl add KIND --date DATE --desc TEXT --line LINE... --treatment TREATMENT --reason REASON [--counterparty CP] [--evidence EVD]... [--clear TARGET]... [--decision-reason REASON] [--draft] [--book DIR]"
        ]
    ShowCommand ->
        [ "owl show ID [--book DIR]"
        ]
    PolicyCommand ->
        [ "owl policy list [--book DIR]"
        , "owl policy show NAME@V [--book DIR]"
        , "owl policy adopt --from DATE [--retrospective] [--rounding down|up|half-up|half-even] [--threshold JPY] --reason REASON [--book DIR]"
        ]
    BookCommand ->
        [ "owl book rename NAME --reason REASON [--book DIR]"
        , "owl book entity NAME --kind ENTITY-KIND --reason REASON [--book DIR]"
        , "owl book currency CODE --reason REASON [--book DIR]"
        , "owl book time-zone ZONE --reason REASON [--book DIR]"
        ]
    AccountCommand ->
        [ "owl account list|tree [--element asset|liability|equity|income|expense] [--book DIR]"
        , "owl account show CODE [--book DIR]"
        , "owl account balance CODE [--as-of DATE] [--subaccount SUB | --all-subaccounts] [--book DIR]"
        , "owl account subaccount list CODE [--book DIR]"
        , "owl account subaccount show SUB [--book DIR]"
        , "owl account add CODE NAME --parent CODE [--summary] [--contra] [--open-item] [--reconcilable] [--book DIR]"
        , "owl account rename CODE NEW-CODE NEW-NAME --reason REASON [--book DIR]"
        , "owl account move CODE PARENT --reason REASON [--book DIR]"
        , "owl account deactivate|reactivate CODE --reason REASON [--book DIR]"
        , "owl account subaccount add ACCOUNT CODE NAME [--book DIR]"
        , "owl account subaccount change ACCOUNT CODE NEW-CODE NEW-NAME --reason REASON [--book DIR]"
        , "owl account subaccount deactivate|reactivate ACCOUNT CODE --reason REASON [--book DIR]"
        , "owl account subaccount-requirement ACCOUNT required|optional --reason REASON [--book DIR]"
        ]
    Master ->
        [ "owl master list accounts|office|counterparty|template [--book DIR]"
        , "owl master office|counterparty|template list [--book DIR]"
        , "owl master office|counterparty|template show ID [--book DIR]"
        , "owl master office add OFFICE [--book DIR]"
        , "owl master office change OFF OFFICE --reason REASON [--book DIR]"
        , "owl master office set-primary OFF --reason REASON [--book DIR]"
        , "owl master office close OFF --date DATE [--successor OFF] --reason REASON [--book DIR]"
        , "owl master counterparty add PARTY [--book DIR]"
        , "owl master counterparty change CP PARTY --reason REASON [--book DIR]"
        , "owl master counterparty deactivate|reactivate CP --reason REASON [--book DIR]"
        , "owl master template add TEMPLATE [--book DIR]"
        , "owl master template change TPL TEMPLATE --reason REASON [--book DIR]"
        , "owl master template deactivate|reactivate TPL --reason REASON [--book DIR]"
        , "owl master template apply TPL --date DATE [--desc TEXT] [--amount LINE-NO=JPY]... --reason REASON [--book DIR]"
        ]
    Amend ->
        [ "owl amend JE --method correct|adjust OUTLINE --line LINE... --desc TEXT [--post] [--reverse-on next-year|next-period|DATE] DETAILS [--book DIR]"
        , "owl amend EVT (--correct | --add-info) CONTENT --reason REASON [--known-on DATE] [--book DIR]"
        , "owl amend DEC SUBJECT... DECISION --because REASON [--book DIR]"
        , "owl amend CLR ACCOUNT --date DATE --to TARGET... --reason REASON [--memo TEXT] [--book DIR]"
        , "owl amend OBS EVT --reason REASON [--book DIR]"
        ]
    Import ->
        [ "owl import list [--book DIR]"
        , "owl import show IMP [--book DIR]"
        , "owl import FILE --profile NAME[@VERSION] --account CODE [--from DATE --to DATE] [--book DIR]"
        , "owl import profile NAME --date COL [--date-format ymd-slash|ymd-hyphen] (--amount COL | --in COL --out COL) --description COL... [--counterparty COL] [--reference COL] [--balance COL] [--encoding utf-8|cp932] [--delimiter C] [--header-rows N] [--plain-amounts] [--negative minus|triangle|parentheses] [--book DIR]"
        ]
    Find ->
        [ "owl find (--kind evidence|observation|event|policy|assessment|decision|journal|clearing|reconciliation|asset|import|account|subaccount|close|report|office|counterparty|template | --date DATE | --from DATE --to DATE | --amount JPY | --account ACCOUNT | --counterparty CP | --text TEXT)... [--book DIR]"
        ]
    Review ->
        [ "owl review [--book DIR]"
        ]
    Items ->
        [ "owl items [--account ACCOUNT] [--counterparty CP] [--overdue] [--all] [--as-of DATE] [--at TX] [--book DIR]"
        ]
    Check ->
        [ "owl check [--book DIR]"
        ]
    Status ->
        [ "owl status [--period YYYY-MM] [--book DIR]"
        ]
    Doctor ->
        [ "owl doctor [--book DIR]"
        ]
    Unlock ->
        [ "owl unlock --force [--book DIR]"
        ]
    Backup ->
        [ "owl backup DEST [--book DIR]"
        , "owl backup verify PATH"
        ]
    Restore ->
        [ "owl restore BACKUP DIR"
        ]
    Init ->
        [ "owl init DIR --name NAME --entity ENTITY --fy-start DATE --office-name NAME --office-address ADDRESS --office-opened-on DATE"
        ]
    Migrate ->
        [ "owl migrate --to 2 [--dry-run] [--book DIR]"
        ]
    Recover ->
        [ "owl peer recover --choices [--book DIR]"
        , "owl peer recover --choose ID [--book DIR]"
        , "owl peer recover [--reset-passkey ACTOR [--label LABEL]] [--book DIR]"
        ]
    RotateKeys ->
        [ "owl peer rotate-keys [--book DIR]"
        ]
    Actor ->
        [ "owl actor setup NAME [--passkey] [--label LABEL] [--require-approval] [--book DIR]"
        , "owl actor invite NAME [--role owner|member] [--book DIR]"
        , "owl actor invite --passkey-for ACTOR [--book DIR]"
        , "owl actor join CODE [--label LABEL] [--book DIR]"
        , "owl actor invitations [--book DIR]"
        , "owl actor withdraw INVITATION --reason REASON [--book DIR]"
        , "owl actor list [--book DIR]"
        , "owl actor show [ACTOR] [--book DIR]"
        , "owl actor role ACTOR owner|member [--book DIR]"
        , "owl actor retire ACTOR --reason REASON [--book DIR]"
        , "owl actor passkey revoke ACTOR LABEL --reason REASON [--book DIR]"
        , "owl actor policy require|optional [--book DIR]"
        ]
    SignIn ->
        [ "owl signin [ACTOR] [--book DIR]"
        , "owl signout [--book DIR]"
        , "owl whoami [--book DIR]"
        ]
    Peer ->
        [ "owl peer invite [--listen ADDR] [--address ADDR] [--role owner|bookkeeper|viewer] [--book DIR]"
        , "owl peer join CODE [--book DIR]"
        , "owl peer list [--book DIR]"
        , "owl peer show [PEER] [--book DIR]"
        , "owl peer role PEER owner|bookkeeper|viewer [--book DIR]"
        , "owl peer revoke PEER --reason REASON [--trusted-until TX] [--book DIR]"
        ]


-- | 書き方の中で名前だけを示した部分の中身。
usageTerms :: [(Text, Text)]
usageTerms =
    [ ("LINE", "ACCOUNT[:SUB]:dr|cr:JPY[:CP[:DUE]][:AXIS=VALUE]...")
    , ("TARGET", "ORIGIN-LINE:RESOLVING-LINE=JPY")
    ,
        ( "CONDITIONS"
        , "[--date DATE | --from DATE --to DATE] [--amount JPY] [--account ACCOUNT] [--counterparty CP] [--text TEXT]"
        )
    ,
        ( "CONTENT"
        , "--kind KIND --date DATE --desc TEXT --amount JPY [--counterparty CP] [--contracted DATE] [--invoiced DATE] [--settled DATE] [--available DATE] [--item TEXT]... [--contract CON]"
        )
    ,
        ( "DECISION"
        , "OUTLINE (--line LINE... --desc TEXT [--post] [--reverse-on next-year|next-period|DATE] [--correct JE | --adjust JE] | --no-posting [--why TEXT]) DETAILS"
        )
    ,
        ( "OUTLINE"
        , "--kind recognition|non-recognition|measurement|classification|estimate|settlement --treatment T --date DATE"
        )
    ,
        ( "DETAILS"
        , "[--reason REASON] [--change estimate|presentation|none|policy:NAME@V|error:ASM[,ASM]] [--basis NAME=VALUE]... [--effect FY:ACCOUNT:JPY]... [--impracticable FY=REASON] [--manual]"
        )
    ,
        ( "TERMS"
        , "--title TITLE --from DATE [--kind lease|subscription|insurance|loan|service|other] [--counterparty ID] [--to DATE] [--renewal none|manual | --renewal auto --renewal-months N] [--notice-days N] [--amount JPY --cycle-months N --first-payment DATE] [--note TEXT]"
        )
    ,
        ( "DUES"
        , "--first DATE --due same-day|month-end --every N --times N --holiday keep|previous|next|next-in-month"
        )
    ,
        ( "COUNTING"
        , "(--day-count 365|actual --count-ends first|last|both|neither --count-to original|moved | --day-count monthly-365|monthly-actual) --round down|up|half-up|half-even"
        )
    , ("ANSWER", "yes:REASON|no:REASON|undetermined:REASON")
    , ("OFFICE", "--name NAME --address ADDRESS --opened-on DATE [--postal CODE]")
    ,
        ( "PARTY"
        , "--name NAME --role customer|supplier|other... [--kana TEXT] [--registration NUMBER] [--terms TEXT] [--invoice-checked DATE]"
        )
    , ("TEMPLATE", "--name NAME --desc TEXT [--term TEXT]... --line ACCOUNT[:SUB]:dr|cr[:JPY[:CP]]...")
    ]
