# 11. CLI

## 11.1. 原則

- 形式：`owl <名詞|動詞> [下位コマンド] [引数] [オプション]`。オプション名は全コマンドで同じ意味に統一する（`--date`, `--reason`, `--as-of`, `--at`, `--period`, `--yes`, `--dry-run`）（UX-001）。記録するコマンドは共通して `--actor <Actor>`（この記録の主体。ID か名前）と `--approve`（任意の操作もスマートフォンで承認してから確定する）を受け取る。記録しないコマンドに付けたら使えないオプションとして断る。
- そのコマンドが使わないオプションは、黙って捨てずに拒む（UX-001・UX-012。入力した値が消えて別の結果になるのを防ぐ）。引数を読み終えた後に、オプションを一つずつ外した引数と値を差し替えた引数を読み直し、どれでも結果が変わらないオプションを「使われていない」として名指しで拒む（`Interface.Cli.parseInvocation`）。既定と同じ値を指定したオプションは、値を差し替えると結果が変わるので拒まない。オプションの後ろの語は、値のこともフラグの後の位置引数のこともあるので、両方の読み方（値として：オプションと値を外す・値を差し替える／フラグとして：オプションだけを外す）で確かめ、どちらかで結果が変わらなければ拒む。同じオプションを二度指定して一方が使われていないときは、「使われていない」ではなく重複として名指しで拒む（`DuplicateOption`）。
- `owl --help` はすべての書き方を一行に一つずつ、`owl <コマンド> --help` はそのコマンドの書き方だけを示す（UX-002）。書き方の正本は `Interface.Cli.Usage` で、そこに示したすべての書き方（省ける部分・選べる語を一つずつ変えたもの）を引数の読み方が受け付けることを、テスト（`Interface.Cli.UsageSpec`）で確かめる。
- 引数を読めなかったときは、直すところ（この書き方では使えないオプション・値のないオプション・足りないオプション・受け付けない値）を名指しし、入力に当てはまる書き方だけを示す（UX-019。`Interface.Cli.Diagnosis`）。すべてのコマンドの一覧は並べない。直すところは、書き方と見比べ、一か所だけ変えた引数を読み直して選ぶ。
- 出力は「概要 → 詳細」の段階表示とし、詳細は識別子を指定した `owl show`・`owl explain` で得る（UX-006）。
- 金額は 3 桁ごとに区切り、単位を必ず示す（NFR-I18-003）。表では列の見出しに「（円）」を付け、文の中では英語は `JPY 1,000,000`、日本語は `1,000,000 円` とする。金額は科目の通常の側を正で示す。試算表だけは借方残高を正・貸方残高を負で示し、その旨を表の下に書く。
- 状態は必ず語で示し、色は補助とする（`PASSED`/`INFO`/`WARNING`/`ERROR`/`NOT CHECKED`/`N/A`）。コマンドの出力は色を使わない（UX-009）。
- 機械可読な安定した出力は `owl export --format json|csv` が返す（UX-011）。
- 対話と非対話（DEC-003）：必須項目が不足し、端末が対話可能で `--no-input` がない場合は質問で補う（`owl add` 等）。非対話時は不足項目を列挙して `E-CLI-001` とする。確認（10.2）も同じ規則に従う。
- 表示言語は英語と日本語（DEC-020）。保存済み設定、`OWL_LANG`、`LANG`、`LC_ALL` の順で決め、既定は英語とする（11.7.2）。文言は `messages/` の JSON 定義にだけ置き（DEC-040）、書き出し（`owl export`）の内容とエラーコードは言語によらず同一とする。
- 標準出力・標準エラーは UTF-8 に固定する（Windows コンソールを含む）。

## 11.2. コマンド体系

| コマンド | 下位コマンド・主な引数 | 主な要件 | 優先 |
| --- | --- | --- | --- |
| `owl init <dir>` | `--name --entity --fy-start --office-name --office-address --office-opened-on`。初回拠点を主たる拠点として作成し、組織・最初の端末・鍵を作り、復旧コードを表示する。続けて最初の利用者の名前・パスキー・承認の要否を尋ねる（6.25.8。名前を空にすれば飛ばせる） | FR-BOOK-001, FR-MST-001, UC-001 | P0 |
| `owl master office` | `add / list / show / change <OFF> --reason / set-primary <OFF> --reason / close <OFF> --date --reason` | FR-MST-001 | P0 |
| `owl master counterparty` | `add / list / show / change <CP> --reason / deactivate <CP> --reason / reactivate <CP> --reason` | FR-MST-004 | P0 |
| `owl master list` | `office / accounts [--element] / counterparty / template`。科目は会計要素別・親子・コード順に表示する | FR-MST-002, FR-MST-006 | P0 |
| `owl taxpayer` | `register --legal-name [--business-name] / show / profile add|correct <課税期間> --from --to --type individual|corporation|non-business --filing blue|white|none --consumption-tax taxable|exempt|not-in-business [--invoice <登録番号> --invoice-on <登録日>] --fiscal-year <FY> --rules <規則の組の版> [--base-taxable-sales] [--base-sales] [--extension <月数>] [--reason] / method select <課税期間> general|simplified|two-tenths|three-tenths [--answer <前提>=yes|no …] [--applied-on] [--election <EVD>] / history`。方式の選択は規則による評価を、規則の版・出典・一次資料の確認日とともに示す。事業をしていない個人の課税期間は `--type non-business --filing none --consumption-tax not-in-business` で記録する（6.18.4） | FR-TXP-* | P0 |
| `owl tax` | `assess <対象> --period <課税期間> --category taxable|non-taxable|not-subject|export-exempt --rule <規則> [--rate <%>] [--amount <課税標準の額>] [--tax <税額>] [--evidence <EVD> …] [--answer <前提>=yes|no …] / reassess <TAX> <同じ内容> --reason / confirm <JE>/<n> [--treatment <区分>] [--rate <%>] [--price with-tax|without-tax|unconfirmed] [--tax <税額>] [--registration <番号> [--checked-on <日>] | --not-registered --checked-on <日>] --reason / return <課税期間> --of income|consumption|corporate|resident|business|depreciable-asset --on <提出日> [--report <RPT>] [--amends <RTN> [--by-authority] --reason] / return withdraw <RTN> --reason / returns / list / show <TAX>`。`return` は提出した申告の記録で、申告書は作らない（6.30.4）。判定は仕訳を作らない。`confirm` は明細の消費税の、後から確かめた項目を記録する。仕訳は変えず、前の値と理由を残す。前提に答えていなければ要確認 | FR-TAX-001〜004, 008, 014, FR-JNL-015, FR-AMD-001・002・004 | P0 |
| `owl status` | `[--period <YYYY-MM>]`。未消込と期限超過は集計した日を示し（省けば今日、期間を指定すれば期間の末日。期間の途中なら今日）、その日より後の会計日の転記済みの仕訳があれば、含めていない件数を示す。正本の整合性に問題か警告（巻き戻しの疑いなど）があれば内容を示し、次の操作の最初に `owl check` を挙げる | UX-004, UX-005, 17.3, FR-BOOK-005 | P0 |
| `owl doctor` | `[--book DIR]`。診断した帳簿のフォルダ（絶対パス）・端末の ID・hushway と shittaka の実行ファイル・鍵の読込・正本の読込で見つかった整合性の問題と警告（巻き戻しの疑いなど。`owl check`・`owl status` と同じ判定）・残った書込のロック（9.5.3）・同期のプロセスを順に示し、問題には直し方を添える。何も変更しない。問題があれば終了コード 1。端末の ID が読めなければ、それを使う帳簿の検査を省いたことを示す | UX-022 | P0 |
| `owl account` | `add / list / show / tree / balance [--subaccount <SUB> | --all-subaccounts] / rename / move / deactivate / reactivate / subaccount add|list|show|change|deactivate / subaccount-requirement <科目> required|optional` | FR-ACC-*, FR-MST-002〜003 | P0 |
| `owl period` | `list / add-year --from <日> --to <日> / reopen <締め> --reason [--already-filed]`。申告済みの期間の締めは、申告の税目・期間・提出日を示して止まり、`--already-filed` を付けると再開する（6.30.4） | FR-PRD-*, FR-CLS-017 | P0 |
| `owl policy` | `adopt --from <日> [--retrospective] [--rounding down|up|half-up|half-even] [--threshold <円>] --reason`（方針の内容は `owl show`・画面で確かめる） | FR-POL-* | P0 |
| `owl book` | `rename <名前> / entity <名前> --kind 個人事業主|法人|個人 / currency <通貨> / time-zone <時間帯>` `--reason` | B3, FR-BOOK-* | P0 |
| `owl opening` | `--date <日> --line <科目>[:<SUB-ID>]:<dr|cr>:<金額>[:<CP-ID>[:期日]] … --reason`。開始残高の下書き仕訳を作り、`owl post` で確定する。証憑は `owl evidence link`・`waive` で付ける | FR-BOOK-004, FR-MST-003〜004 | P0 |
| `owl evidence` | `add <file> --electronic --date --amount --counterparty [--kind <書類の種類>|other:<名前>] / list / show <EVD> / search --date --amount --counterparty / counterparty <EVD> <CP> --reason / confirm-fields <EVD> [--date] [--issued] [--amount] [--counterparty] [--issuer] [--recipient] [--registration] [--content] [--tax <税率%>:<対価>:<税額>]… / link <EVD> <対象> [--note] / unlink <LINK> --reason / supersede <旧 EVD> <新 EVD> --reason / withdraw <EVD> --reason / waive <対象> --not-required|--unobtainable|--not-yet|--lost|--legal-exception <規則>@<版> --reason / revoke-waiver <WAV> --reason / fetch <EVD> [--from <peer>]` | FR-EVD-*, FR-ETX-003, FR-MST-004 | P0 |
| `owl import` | `<csv> --profile <名前>[@版] --account <科目コード> [--from <日> --to <日>]` / `profile <名前> --date <列> [--date-format ymd-slash|ymd-hyphen] (--amount <列> | --in <列> --out <列>) --description <列>… [--counterparty|--reference|--balance <列>] [--encoding utf-8|cp932] [--delimiter <文字>] [--header-rows <行数>] [--plain-amounts] [--negative minus|triangle|parentheses]`（列は見出しの名前か 1 から数えた番号。同じ明細の再取込は拒否） | FR-IMP-* | P0 |
| `owl match` | `[OBS]`（未解決一覧・候補）`/ confirm OBS EVT / reject OBS EVT / duplicate OBS <元の OBS> / ignore OBS / unresolve OBS`（記録する操作は `--reason` を必須とする） | FR-MAT-* | P0 |
| `owl add <kind>` | `--date --desc --line <科目>[:<SUB-ID>]:<dr|cr>:<金額>[:<CP-ID>[:期日]] … --treatment <処理> --reason [--counterparty <CP>] [--evidence EVD …] [--clear <対象> …] [--decision-reason] [--draft]`。種類と処理は画面と同じ入力語（`Catalog.Token`）で、欄の読み方と検証は画面の取引の入力と共有する。`--reason` は記録の理由、`--decision-reason` は判断の理由。既定で確定まで行い、`--draft` は下書きにとどめる。未登録の相手方は先に登録して ID を選ぶ | FR-EVT-*, FR-MST-004, 7.1 | P0 |
| `owl event` | `confirm <EVT> / discard <EVT> / edit <EVT> <内容> / revise <EVT> --correct|--add-info <内容> --reason [--known-on] / retract <EVT> --reason [--known-on] / link <EVT> <EVT> --kind settles|returns|refunds|related|modifies [--amount] / unlink <LINK> --reason`（内容：`--kind <種類> --date --desc --amount [--counterparty] [--contracted|--invoiced|--settled|--available <日>] [--item …] [--contract]`。表示は `owl show <EVT>`） | FR-EVT-* | P0 |
| `owl decide` | `new <対象…> <判断> [--propose]` / `supersede <DEC> <対象…> <判断> --because <理由>` / `confirm <DEC> [--desc <摘要> [--post]]` / `withdraw <DEC> --reason`（判断：`--kind recognition|non-recognition|measurement|classification|estimate|settlement --treatment --date (--line …[--correct <JE>|--adjust <JE>] | --no-posting [--why]) [--reason] [--change estimate|presentation|policy:<名前>@<版>|error:<DEC>,…] [--manual]`） | FR-DEC-* | P0 |
| `owl review` | 未確定事項（下書き事実・提案判断・要再判断・不正な下書き仕訳）の一覧と確定 | FR-DEC-007, FR-DEC-008, 7.2 | P0 |
| `owl journal` | `new --date --desc --line … --reason / edit <JE> --date --desc / add-line <JE> --line / edit-line <JE>/<n> --line / remove-line <JE>/<n> / discard <JE> / distinct <JE> <JE>… --reason / show / list`。`distinct` は、日付と明細が同じ仕訳を別の取引だと記録する（`CHK-JNL-02`）。明細は勘定科目と任意の補助科目・取引先 ID を指定。P1 の拠点付与は `new` 時に `--office <OFF>` を指定 | FR-JNL-007, FR-JNL-009, FR-MST-001, FR-MST-003〜004 | P0（拠点付与は P1） |
| `owl master template` | `add / list / show / change <TPL> --reason / deactivate <TPL> --reason / reactivate <TPL> --reason / apply <TPL> [入力欄で修正]` | FR-MST-005 | P1 |
| `owl post` | `<JE> [--ack-duplicate <JE> … --reason] | --all-valid [--period]` | FR-JNL-* | P0 |
| `owl reverse <JE>` | `--date --reason [--cascade]` | FR-COR-001, FR-COR-006 | P0 |
| `owl amend <ID>` | 種別で振り分け：JE→訂正・差額修正（`--method correct|adjust`）、EVT→改訂（`--corrects|--adds`、`--known-on`）、DEC→判断の改訂（`--change <変更区分>`、＋仕訳の訂正）、CLR→消込の訂正、OBS→関連付けの訂正 | FR-COR-*, FR-CHG-001, FR-EVT-007, FR-DEC-009, FR-CLR-010 | P0 |
| `owl assess` | `error <対象…> --existed <回答> --obtainable <回答> --reasonable <回答> --conclusion prior|current|not-error [--known-on]` / `materiality <ASM…> [--other <ASM>]… [--measure <名前>:<誤謬>:<基準名>:<基準額>]… [--factor <要素>:yes|no:<説明>]… --conclusion material|not-material` / `supersede <ASM> error|materiality … --because` / `confirm <ASM>` / `withdraw <ASM> --reason`（共通：`--reason [--standard ias8]…`、回答は `yes|no|undetermined:<理由>`） | FR-CHG-002〜004 | P0 |
| `owl recurring` | `[list] [--as-of] / show <定期取引> [--as-of] / add --desc --every month\|year [--month] --day <日>\|month-end --from [--to] (--line … \| --template <辞書>) [--amount <番号>=<円>…] [--contract <契約>] / change-amount <定期取引> --from --amount … --reason / stop <定期取引> --from --reason / draft <定期取引> --on <日付> [--amount …] / draft --due [--through]`。引数なしは、処理していない回と登録の一覧。下書きは `owl post` で確定する（6.24.3） | FR-MGT-003 | P1 |
| `owl contract` | 台帳：`list / show <契約> / add / change <契約> --reason / terminate <契約> --on --reason / link-evidence・unlink-evidence <契約> <証憑> --reason`（6.26）。条件・支払い・期間配分の操作は `owl schedule` の行と 6.34.7 を見る | FR-CTR-* | P1 |
| `owl schedule` | `[--as-of --counterparty] / show <契約> [--as-of] [--all | --payment <回|期日> | --csv <ファイル>] / apportionments [--as-of --counterparty] / apportionment <契約> [--number --as-of --csv]`。契約は ID・題名・取引先の名前で指定する。条件は `owl contract terms / amend / prepay`、支払いは `settle / match / unmatch / accrue`、前払・前受の期間配分は `apportion / end-apportionment / retract-apportionment`（いずれも `[--dry-run]`）で記録する（6.34.7） | FR-SCH-001, FR-SCH-002, FR-SCH-005〜009 | P1 |
| `owl deadlines` | `[--from --to] [--all] / complete <期限> [--on --note] / reopen <期限> --reason / adopt-rules [--rules]`。申告・保存・契約の申出・返済の回などの期限を日付順に示し、済ませた記録を付ける（6.27） | FR-DLN-* | P1 |
| `owl items` | `[--account --counterparty --overdue --as-of --at --all]` | FR-OPN-* | P0 |
| `owl asset` | `register <名前> --acquired [--available] [--serial] [--fact <EVT> …] / available <RES> --date --reason / establish <RES> --recognition <DEC> --asset-account --accumulated-account --expense-account --cost --life-months --residual --reason / list / show / schedule / depreciate <YYYY-MM> --date [--draft] / revise <RES> --from --life-months --residual --reason / dispose <RES> --fact <EVT> --date --proceeds --cash-account --gain-account --loss-account --reason [--draft]` | FR-AST-*, DEC-013 | P0 |
| `owl clear` | `<科目> --date --to <発生明細>:<解消明細>=<金額> … [--memo] / cancel <CLR> --reason / correct <CLR> <科目> --date --to … --reason / candidates <明細>`（候補は P1） | FR-CLR-* | P0 |
| `owl reconcile` | `start <科目> --from <日> --until <日> [--import <IMP> …] [--balance <金額> --balance-date <日> --balance-evidence <EVD>] [--replaces <REC>] / pair <REC> <OBS> <明細> [--reason] / unpair <REC> <OBS> --reason / justify <REC> <項目> --kind timing|external|other --reason / confirm <REC> / show` | FR-REC-* | P0 |
| `owl show <ID>` | 任意の識別子の詳細 | UX-014 | P0 |
| `owl find` | `--date --amount --account --counterparty --text --kind` | UX-013 | P0 |
| `owl explore <文字列>` | `[--limit]`。あいまいな語で近い記録の候補を示す（shittaka。8.31）。候補は法定保存の評価に使わない | FR-SRH-* | P1 |
| `owl log [ID]` | Tx の履歴（統合 Tx・解決 Tx・除外した Tx・端末を含む） | FR-HIS-001, FR-HIS-002, FR-DST-006 | P0 |
| `owl feed` | （未実装）`[--actor <利用者>] [--peer <端末>] [--kind <記録の種類>] [--from --to] [--limit N | --all] [--unseen] [--mark-seen]`。誰が何をしたかを文で、新しいものから示す（6.14.5）。隠した件数を必ず示す | FR-HIS-006, FR-HIS-007 | P1 |
| `owl label` | `<name> [TX] / list` | FR-VER-001 | P0 |
| `owl trace <ID>` | `[--up|--down]` 由来と訂正の連鎖を直線的に表示 | FR-TRC-011, 17.7 | P0 |
| `owl graph <ID>` | `--depth --relations <関係,…> --kinds <種類,…> --period <YYYY-MM|YYYY> --as-of --at --limit`。関係と種類は構成子名のケバブケース（`evidenced-by`・`journal`） | FR-GRP-* | P0 |
| `owl view` | `[TABLE] [--visual] [--book DIR]`（未実装）。既定は CLI の表。`--visual` のときだけ、同じ端末のブラウザで読む読み取り専用の表示を前面で開く（第16章） | FR-VIS-001〜018, UX-023 | P2 |
| `owl explain` | `<ID> | balance <科目> [--as-of] | figure <報告> <行>` | FR-TRC-013, FR-TRC-014, 17.5 | P0 |
| `owl diff <A> [<B>]` | `[--as-of 日付]`（B の既定は現在の状態、集計の会計日の既定は今日） | FR-DIF-*, 17.6 | P0 |
| `owl check` | `[--book <dir>]`。正本をすべて読み直して照合した結果に続けて、帳簿の内容の検証（7.2）を一つずつ、状態の語と該当する記録で示す。該当のない検証も示し、未検証・対象外を合格と区別する。CLI は原本のファイルの状態を読まないので、証憑のファイルの検査は未検証になる。Error があれば終了コード 1、警告か未検証だけなら 3（11.6） | 21.3 | P0 |
| `owl close` | `<period> | --year <FY>` `[--dry-run] [--ack <CHK>=<理由> …]`。CLI は原本のファイルの状態を読まないので、証憑のファイルの検査は NOT CHECKED になり、承認（`--ack`）が要る | FR-CLS-* | P0 |
| `owl report` | `lineage <RPT>（版の関係・根拠の判断・承認と交付・各表示行の構成） / subsequent <RPT>（決算日の後に発生した・知った事実。分類はしない） / finalize tb|bs|pl (--as-of <日> | --from <日> --to <日>) [--include-drafts] [--title] [--note …] / approve <RPT> --date / issue <RPT> --date --channel publication|submission|delivery --recipient [--ref] [--note] / restate <RPT> --decision <DEC>… / retro <RPT> --policy <名前>@<版> --decision <DEC>… / reclassify <RPT> --reason`（修正は `[--title] [--note …]`） / `tb | bs | pl | journal | ledger <科目>` `[--period --as-of --at --include-drafts --office <OFF> --dept <DPT> --dim <DIM>=<値>]` `/ list / show <RPT>`（`--include-drafts` は tb・bs・pl だけ） | FR-RPT-*, FR-HIS-014, FR-MST-001, FR-MGT-001, FR-MGT-002 | P0（restate・retro・reclassify・`--office`・`--dept`・`--dim` は P1） |
| `owl dim` | `[list]（軸・値・科目ごとの要否） / show <軸> --account <科目> [--from --to --at]（値ごとの金額・未割当・元帳との照合・確定後の変更） / add <名前> / value add <DIM> --code --name --from [--to] / value change <DIM> <値> [--code --name --from --to\|--no-end] --reason / stop <DIM> --reason / require <科目> <軸> required\|optional\|unused --reason / retag <JE>/<明細> [--office] [--dept] [--dim <DIM>=<値>]… [--clear <軸>]… --reason`。`<軸>` は `office`・`dept` か分析軸の名前・短縮 ID。仕訳の明細（`--line`）では末尾に `:office=<OFF>`・`:dept=<DPT>`・`:<DIM>=<値>` を付ける | FR-MGT-001 | P1 |
| `owl dept` | `[tree] [--as-of] / show --account <科目> [--from --to --at] [--restate <日付>\|--by-office] / add --code --name --from / close <DPT> --on --reason / hierarchy adopt --from (--parent <DPT>=<上の DPT>… \| --top <DPT>…) --reason`（挙げなかった部門は、直前の版の位置のまま） | FR-MGT-002 | P1 |
| `owl reversal` | `[list] [--as-of] / draft <仕訳>\|--due / withdraw <仕訳> --reason`（予定は、仕訳を作る `owl journal new`・`owl decision new`・`supersede`・`owl amend`・`owl decide confirm` の `--reverse-on next-year\|next-period\|<日付>` で付ける） | FR-MGT-004 | P1 |
| `owl budget` | （未実装）`add <期間> --edition <名前> --line <科目>[:<軸>]=<金額> … / variance [--edition --period --dim]` | FR-MGT-005 | P2 |
| `owl alloc` | （未実装）`rule add|adopt / preview <ALC> --period / draft <ALC> --period` | FR-MGT-006 | P2 |
| `owl forecast` | `[run]（週ごとの残高・加えた予定・数えなかったもの） / validate（モデルと過去の時点での検証） / settlement（取引先ごとの回収の傾向）`。共通：`[--as-of <今日までの日>] [--horizon <週。104 まで>] [--trials <模擬の回数>] [--seed <種>] [--floor <円>]`。モデルの選択・記録軸の時点・シナリオは未実装 | FR-MGT-007, FR-MGT-009〜014 | P1（多状態・BSTS・階層ベイズは P2） |
| `owl sandbox` | `new <名前> [--from <参照>]（作るだけで、切り替えない） / list / switch <SBX> / leave（正本に戻す） / diff [<SBX>] [--as-of <日付>] / discard <SBX>`。`<SBX>` は短縮 ID か、一つだけに付いた名前。使っている間は、すべての出力の先頭に仮想帳簿であること・起点・正本との差分を示す（6.24.8） | FR-MGT-008 | P1 |
| `owl export` | `journal \| report [REPORT] \| trace [ID] \| all` `[--format …]（journal は csv・json、report は csv・json・text、trace・all は json） [--out NEW_FILE] [--period YYYY-MM \| --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--counterparty CP]` | FR-EXP-* | P0 |
| `owl compliance` | `status [--evidence EVD | --period] / retention [EVD] / rules [--show <rule>] / reassess [--evidence EVD] / classify <EVD> --as electronic|scanner|book|document|reference --reason / oblige <EVD> --period <課税期間> --category <書類の区分> [--base-day] [--deduction yes|no] [--loss-year yes|no] / recalculate <OBL> --reason / release <OBL> --reason / measure <EVD> --measure <措置> [--regulation <EVD>] [--obligation <OBL>] --detail / practice <課税期間> --search <検索の経路> [--answer <前提>=yes|no]… / export --from --to --out [--format csv|text]` | FR-PRS-*, FR-ETX-*, FR-RET-*, FR-RUL-*, FR-INS-* | P0（完全な出力は P1） |
| `owl storage` | `add <種類> <場所> / list / show <STO> / verify [--evidence --storage] / scan / put / locate <EVD>` | FR-STG-* | P0（ローカル）、P1（NAS・S3） |
| `owl peer` | `invite [--listen アドレス] [--address アドレス] [--role owner\|bookkeeper\|viewer] / join <コード> / list / show [<peer>] / role <peer> <役割> / revoke <peer> --reason <理由> / rotate-keys / recover [--reset-passkey <Actor> [--label ラベル]]`（`--reset-passkey` は、すべてのパスキーを失った Owner の登録を復旧と同じ Tx で初期化する。`show` の省略時は自端末。`<peer>` は短縮 ID でもよい） | FR-MEM-* | P0 |
| `owl actor` | `setup / invite <表示名> [--role owner|member] / invite --passkey-for <Actor> / join <コード> / list / show <Actor> / role <Actor> <役割> / retire <Actor> --reason / passkey revoke <Actor> <パスキー> --reason / policy require|optional`。承認を求める操作は QR を表示してスマートフォンでの本人確認を待つ。`setup <表示名> [--passkey] [--label ラベル] [--require-approval]` は最初の Owner の登録と、任意でパスキーの登録・承認必須への切替まで行う。`join <コード> [--label ラベル]`。ほかのコマンドも `--approve` を付ければ、方針が求めなくても承認を受けて記録する | FR-ACT-* | P1 |
| `owl signin` / `owl signout` / `owl whoami` | この端末でのサインイン（`signin [<Actor>]`）・サインアウト・今の主体と種類とセッションの期限 | FR-ACT-010 | P1 |
| `owl serve` | `[--book <dir>] [--listen <アドレス>] [--dial <アドレス>]…`。同期のプロセスを前面で動かし、状態が変わるたびに示す。Ctrl+C か `owl sync stop` で終わる（9.9.1） | FR-SYN-009, FR-DST-002 | P0 |
| `owl sync` | `start / stop / status / conflicts / resolve --keep <系列> --reason / quarantine [--discard <id>]` | FR-SYN-*, FR-DST-* | P0 |
| `owl backup` | `<dest> / verify <path>` | NFR-BKP-*, 9.14 | P0 |
| `owl restore` | `<backup> <dir>` | NFR-BKP-003〜005 | P0 |
| `owl migrate` | `--to 2 [--dry-run]` | DR-042 | P0 |
| `owl cache` | `rebuild` | DR-054 | P0 |
| `owl redact <ID>` | Tx、または記録に触れるすべての Tx の、抹消できる値を番号とともに示す（9.15.3） | DEC-031, FR-RET-004 | P0 |
| `owl redact <TX> --value <番号>[,<番号>…]` | `--reason [--yes]`。`--yes` がなければ対象と影響だけを示す（9.15.3） | DEC-031, FR-RET-004 | P0 |
| `owl redact --pending` | 宣言したが、実体をまだ消していない抹消と、待っている端末・理由を示す（9.15.4） | FR-RET-004 | P0 |
| `owl redact <EVD>` | `--original --reason [--yes] [--disk <dir>]`。`--yes` がなければ影響だけを示す（9.15.2） | DEC-022, DEC-031 | P0 |
| `owl unlock --force` | 残留ロックの解除 | 9.5 | P0 |

要件定義書 17.2 の候補はすべて同名で採用した。`review` は判断と未確定事項の確認、`sync` は同期の開始・停止・状態・競合の解決、`peer` は端末の登録と失効である。履歴操作だけを目的とするコマンドは持たない。操作体験は状態確認・履歴探索・差分確認を中心とし、外部ツールとの互換性は持たない（DEC-003, DEC-024）。

## 11.3. 識別子の入力

- 識別子は完全な UUID、表示形式（`JE-3f9a2c71`）、または末尾 6 桁以上の一意な省略形で指定できる（5.2）。
- 勘定科目は科目コード、科目名、`AC-…` のいずれでも指定できる。曖昧な場合は候補を列挙してエラー。補助科目・取引先・拠点も入力時に一意な項目を選び、記録には ID を保存する。`--counterparty` は自由記述欄ではなく Counterparty ID の選択である。
- 仕訳明細は `JE-…/<n>` で指定する。
- 出力に表示した識別子は、そのまま他のコマンドの引数に使える（UX-014, UX-015）。

## 11.4. 出力

要件定義書 17.3〜17.7 の表示例を標準形とする。識別子の形式のみ本書 5.2 に従う。以下は会計グラフの例（17.4 に対応）。

```
$ owl graph JE-219e2d23/2

● EVD-f26e86ff  Invoice                       JPY 1,000,000
│
● EVT-94eaaa2a  Purchase: equipment            2027-01-10
│
● DEC-114e25e8  Recognized as PPE (CapitalizePPE)
│                 Policy: owl-jp-ifrs-oriented@1
│
● JE-219e2d23/2 Payable recognized  [未払金 Cr] JPY 1,000,000
│
├──● CLR-5978f719  Clearing 2027-02-28          JPY   600,000
│  ├── JE-114e25e8/1  Payment [未払金 Dr]
│  └── OBS-85762cb6   Bank 2027-02-28  -600,000
│
├──● CLR-2f668de9  Clearing 2027-03-31          JPY   400,000
│  ├── JE-0e9cc954/1  Payment [未払金 Dr]
│  └── OBS-6745a960   Bank 2027-03-31  -400,000
│
◆ FULLY CLEARED
  Original     JPY 1,000,000
  Cleared      JPY 1,000,000
  Outstanding  JPY         0
```

由来に欠落がある場合は、該当ノードに `? MISSING EVIDENCE` のように語で示す（FR-TRC-025）。

## 11.5. エラー表示

UX-012 の 4 項目（何が・どの情報が・なぜ・何をすべきか）を固定の構成で表示する。

仕訳・マスタ（拠点・取引先・仕訳辞書）・入力の詰め替えの規則は、規則ごとの文言で示す。それ以外の規則は、付録 D の表からコードと対応する不変条件・要件を引き、規則の名前（包む構成子からの経路）・理由（その不変条件・要件による拒否）・直し方（`owl show`・`owl explain` で記録を確かめて入力を直す）を示す。付録 D にない規則は名前だけを示す。表と実装の一致はテストで確かめる（`Interface.Catalog.Failure.RuleSpec`）。

```
error[E-JNL-001]: journal entry JE-219e2d23 is not balanced
  what : debit JPY 1,000,000 / credit JPY 900,000 (difference JPY 100,000)
  why  : a posted journal entry must have equal debit and credit totals
  fix  : owl journal edit JE-219e2d23   (add or correct a line)
```

エラー出力には識別子と、原因の理解に必要な数値のみを含め、摘要・取引先・証憑の内容は表示しない（NFR-SEC-007）。秘密鍵・招待コード・Exporter の値も表示しない。

法令に基づく判定の出力（`owl compliance`・`owl taxpayer`・`owl tax`・`owl status` の Preservation 欄）には、規則の版・出典・一次資料の確認日を必ず表示する（6.19.3）。

```
$ owl compliance status EVD-5b7c20d9
EVD-5b7c20d9  Invoice (electronic transaction)            NEEDS REVIEW
  obligation   OBL-81d2e6b4  electronic transaction data (retention: owl compliance retention)
  satisfied    original stored (LOC-93b0c5e2, verified 2027-03-01 09:00)
               search: date / amount / counterparty
  unsatisfied  tamper prevention: no measure recorded
  rules        retention.individual.etx 第 1 版
               国税庁 電子帳簿保存法一問一答（問 xx） · 一次資料で確認（2026-12-04）
  note         this assessment is not a determination by the tax authority
```

## 11.6. 終了コード

| コード | 意味 |
| --- | --- |
| 0 | 成功（`check` / `status`：Error・Warning・Not Checked なし） |
| 1 | `DomainError`（不変条件違反等）、`check`：Error あり |
| 2 | 引数の誤り |
| 3 | `check`：Warning または Not Checked のみ（Error なし）。`sync status`：指示なしに終わっている、通信に失敗している、状態を読めない |
| 4 | `InfrastructureError`（ロック、読込不能、形式未対応、書込失敗、復号・署名・鍵、保存先、IPC、ネットワーク） |
| 5 | 確認が必要（`--yes` なしの非対話実行） |
| 70 | 実行時例外（内部エラー。3.6） |

## 11.7. TUI

対話画面を Brick で提供する（`owl [帳簿のフォルダ]`）。CLI と同じユースケース（Application の Port）を呼び、業務規則を持たない。

| 部品 | 責務 | モジュール |
| --- | --- | --- |
| Controller | 入力欄の文字列を読み取り、リクエスト DTO にしてユースケースに渡す。止めるのは日付・金額・選択肢として読めない入力だけで、値の妥当性はドメインが判断する | `Interface.Controller.<コンテキスト>.<ユースケース>` |
| Presenter | レスポンス DTO・失敗・読み取りモデルを表示用の値にする。失敗はコード・何が起きたか（どの明細・どの科目か）・なぜ・どう直すかで示す（11.5）。文言は `Catalog.Failure.<コンテキスト>` に置き、文言がまだない規則は規則の名前を示す。科目はコードと名前、記録は短縮 ID で示し、摘要・取引先名は出さない（NFR-SEC-007） | `Interface.Presenter.<コンテキスト>.<ユースケース>` |
| View | 表示用の値を Brick の部品にする。判断も変換も持たない | `Interface.View.<コンテキスト>.<画面>` |
| OpenBook | IO の外殻。帳簿を読み込み、時計・時間帯・UUIDv7・主体をユースケースに渡し、確定した Tx を Canonical Store に追記する。読み込んだ時点の末端と違えば追記しない（E-STO-002）。分岐した帳簿には書き込まない（E-STO-004） | `Infrastructure.OpenBook` |

- 機能ごとに 1 モジュールとし、まとめファイルを作らない。テストも同じ単位で `test/Interface/...Spec.hs` に置く。
- 帳簿がまだなければ帳簿作成画面で初回拠点（名称・所在地・開設日を含む）も入力する。仕訳の一覧（`Query.JournalView`）から、取引の記録（`n`）・選んだ仕訳の取消（`r`）・設定（`s`、11.7.2）を行う。
- `m` は、文字を入力する画面（入力欄）を除くすべての画面からマスタ画面を開く共通キーとする。入力欄では `m` を文字として受け取る。設定の画面から開くと、編集中の設定は保存せずに捨てる。マスタ画面は拠点・部門・科目（会計要素別）・取引先・仕訳辞書のタブを持ち、`Tab` / `Shift+Tab`（`→` / `←` も同じ）で切り替え、端では反対の端に戻る。開いたときは科目のタブを選ぶ。`Esc` / `m` で仕訳の一覧に戻る。仕訳辞書のタブでは、追加・変更・使用の停止と再開に加え、`a` で選んだ辞書を編集可能な下書きに展開する（金額・摘要・日付を入力欄で修正できる。確定はしない。MS8）。
- 画面下部のキー案内は、Controller が実際に受け付けるキー集合から生成する（`Controller.Keys.keyHints`、書式は `Catalog.Keys.hintLine`）。各画面の案内が受理キーと一致することをテストし、マスタ画面への `m` は入力欄を除く全画面で案内する（FR-MST-006）。
- キー処理は Brick の `Brick.Keybindings` で組む。画面ごとに「操作（`KeyEvent` の型）とその処理」の一覧を一つだけ持ち、`keyDispatcher` と下部の案内の両方をその一覧から作る。既定のキーと操作の説明は Catalog に置く。キーの衝突は `keyDispatcher` が `Left` で返すので、各画面で衝突がないことをテストする。
- マスタ画面では、選んだタブの項目を編集する（FR-MST-008）：`n` 追加・`e` 変更・`d` 使用の停止と再開（拠点と部門は閉鎖）、拠点は `p` 主たる拠点にする、部門は `v` 上の部門の変更（その部門だけを動かした階層の版を採用する）、科目は `v` 移動・`b` 補助科目の追加・`o` 補助科目の指定。補助科目の行を選べば、変更・使用の停止は補助科目に対して行う。使える操作はタブごとに決め、使えない操作は受け付けず案内にも出さない。契約台帳では `s` で、選んだ契約の返済の予定を開く（6.34.7）。操作は選んだ項目の今の値を初期値にした入力欄（`Interface.Forms.Master.masterForm`）を開き、閉じると同じ行を選んだマスタ画面に戻る。
- マスタの項目を受ける入力欄（取引の記録の借方・貸方の科目と取引先、科目の追加・移動の親の科目、補助科目の追加の科目、拠点の閉鎖の後継）では、打った文字から始まる項目を欄のすぐ下に重ねて候補として示す（FR-MST-007、`Controller.Master.Lookup`・`Presenter.Master.Lookup`・`View.Master.Lookup`）。`↓` で候補に移り、`↑`/`↓` で選んで `Enter` で欄に入れ、`Esc` で欄に戻る。候補を選ぶ途中で文字を打てば欄の入力に戻る。`Ctrl+Space`（端末によっては `Ctrl+@` として届くので両方を受け付ける）で、そのマスタの全部の項目を画面の中央に重ねて開く（画面は移らず、入力中の値は保つ）。開いたときは打った文字から始まる最初の項目を選ぶ。どちらのキーも、マスタを受けない欄では受け付けず案内にも出さない。
- 列のある一覧（科目・取引先など）は `Brick.Widgets.Table` で描き、金額の列は右寄せにする。科目表は会計要素ごとに見出しの行を置き、親の下に子を字下げして並べ、補助科目は勘定科目の下に置く（`Query.MasterView`）。
- 消込を一緒に取り消すのは、入力欄で `yes` と答えたときだけとする（J10）。
- 仕訳の一覧と財務画面の `x` は、選んだ記録の説明の画面を開く（FR-TRC-011・FR-TRC-013）。由来と関係を、CLI の `owl trace`・`owl explain` と同じ読み取りモデルから示し、関係の先の記録へ `Enter` で移り、`Esc` で一つ前へ戻る（`Controller.Traceability.Browse`・`View.Traceability.Browse`）。
- 拒否・保存の失敗では帳簿もセッションも変えず、原因と直し方を示す。

### 11.7.1. 通信の表示

画面の右下に、hushway の通信の様子（9.9.4 の `Telemetry`）を重ねて表示する（FR-SYN-009）。業務上の記録ではなく、保存しない。

- 最上行は、幅に収まらなければ版、途中の道筋（遠い側から）の順に省く。今の画面と、記録の主体（本人確認の有無を含む）は最後まで残す（UX-008）。
- 最下行の操作の案内は、案内の途中では切らず、収まらない分を `…` で示す。残りの操作を調べられるよう、`?`（ヘルプ）を先頭に置く。
- 最下行に hushway の状態を固定で表示する：待受中（認証済みの端末の数）・ネットワークに届かない・動いていない・停止した。停止したときは理由（使えない・待受できない理由・停止・IPC の確認の失敗・端末 ID を読めない）を示す。待受を確かめるまでは「動いていない」とし、届かない・止まった状態でも記帳は続けられることを添える（NFR-LOC-001）。不確かな状態を「接続中」と見せない（NFR-REL-005）。
- その上に出来事を 1 行ずつ流す。新しい行が下に入り、古い行は上へ押し上げられ、時間とともに薄くなって消える。同じ出来事は 1 行にまとめて回数を示す。行の数には上限がある。
- 同じ欄に、owl 自身が行った正本の確認（`Telemetry` の `Checked`）を流す。帳簿を開いたとき：全 Tx の `TxDigest` と親の連鎖の照合、自端末の Manifest（番号・末端・Tx の数）の照合、巻き戻しの有無、Manifest の更新前の Tx・帳簿に含めない Tx・中断の残骸。保存したとき：確定した Tx の `TxDigest` の先頭と新しい Manifest の番号。確かめられなかったこと（受け入れた番号の記録を読めない、など）を「問題なし」と見せない（NFR-REL-005）。判定は `Infrastructure.OpenBook` が読込・保存の結果から作る。
- 受け取った `Telemetry` は `Query.NetworkPulse`（純粋な畳み込み）でまとめ、`Interface.Presenter.Network.Pulse` が経過時間から薄さと文言を決め、`Interface.View.Network.Pulse` が右下のレイヤーとして描く。レイヤーは画面の幅いっぱいの行にする（途中の桁から始めると、端末への出力がその桁で上の行の全角文字を切り、「…」に置き換えるため）。
- 時間の経過は Brick の独自イベント（`BChan`）で一定間隔に知らせる。`Brick.Animation` はフレームの列を状態に差し込む仕組みで、経過時間だけで決まるこの表示には使わない。
- 起動の引数：`owl [--offline | --network-demo] [--listen アドレス] [--dial アドレス]… [帳簿のフォルダ]`（`Interface.Cli`）。既定では hushway を起動し、`0.0.0.0:4433` で待ち受ける。`--dial` は起動時に接続する相手。アドレスはポート付きの IPv4（`192.168.1.20:4433`）か、角括弧で囲んだ IPv6（`[2001:db8::1]:4433`）で、IPv6 は最も短い形（RFC 5952）で表示する。ゾーン（`%eth0`）と IPv4 を埋め込んだ IPv6 は受け付けない。`--offline` は hushway を起動しない。読めない引数・組み合わせられない引数は、選んだ言語で理由と使い方を示して終わる（終了コード 2）。
- 何を流すか（hushway・偽の通信・なし）は起動の組み立て（`app/Main.hs`）が決め、画面には `NetworkFeed`（出来事と停止の理由を渡す関数）として渡す。画面は hushway を知らない（9.9.1）。
- `owl --network-demo` は偽の通信（`Infrastructure.NetworkDemo`）を流して表示を確かめる。このとき状態の行に `demo` と示し、本物の通信と区別する。
- 行が消えるまでの秒数は設定（11.7.2）で選ぶ。薄さはその秒数の 1/6・1/2・5/6 で一段ずつ変わる。
- 画面の遷移の待ち：画面の遷移のうち IO が要るもの（入力欄の送信と保存・設定の保存）は、画面のスレッドを止めずに別のスレッドで実行する（`Interface.Tui.Transit` の `transit`）。待つ間は、通信の行と状態の行の間に処理中の行を 1 行挟む。処理中の行は通信の出来事とは別の区画で、地の色を付けて区別し、薄くならない。スピナーと処理の名前（帳簿を作成中・取引を記録中・仕訳を取消中・設定を保存中）、1 秒を過ぎたら待った秒数を示す（`Interface.Catalog.Activity`・`Interface.Presenter.Activity`）。画面の中央には何も出さない。待つ間はキーを受け付けず、同じ操作を二重に送らない。終わったら、結果を終わった時点の画面の状態に当てる（待つ間に届いた通信の表示を失わない）。処理の中の不具合は画面のスレッドで投げ直し、最上位で止める（第 5 章の実行時例外）。IO の要らない遷移はその場で行う。

### 11.7.2. 設定と表示の言語

一覧で `s` を押すと設定の画面を開く（UX-019）。↑/↓ で項目を選び、←/→ で値を変え、Enter で保存し、Esc で保存せずに戻る。変えた値は保存の前から画面に反映し、その場で確かめられるようにする。

| 項目 | 値 | 既定 |
| --- | --- | --- |
| 言語 | English・日本語（言語の名前は、どの言語の画面でもその言語自身の表記で示す） | English |
| カラーテーマ | 燐光グリーン・アンバー・モノクロ（色のない端末でも、明るさと太さで区別できる。UX-009） | 燐光グリーン |
| 通信の表示の秒数 | 2・4・6・8・10・15・20・30 秒 | 6 秒 |

- 設定は端末ごと・利用者ごとの値で、帳簿（Canonical Store）には記録せず、同期もしない。秘密を含まない。保存先は利用者の設定のフォルダ（`XdgConfig`。Windows では `%APPDATA%\owl\settings.json`）で、版付きの JSON にし、一時ファイルに書いてから置き換える（`Interface.Preferences`）。
- 設定のファイルを読めなければ、そのことを知らせてから既定の設定を使う（NFR-REL-005）。保存に失敗したら、そのことを知らせ、選んだ設定は owl を終えるまで使う。
- 設定の画面は機能ごとのモジュールに分ける：`Controller.Preferences.Settings`（キー操作 → 設定の変更。値は端で反対の端に戻り、項目の選択は端で止まる）・`Presenter.Preferences.Settings`・`View.Preferences.Settings`。

**表示の言語（i18n）**：haraglide（DEC-040）を使う。文言の正本は JSON 定義で、型付きメッセージ関数をコンパイル時に生成する。生成コードはリポジトリに置かない。

- 文言は `messages/<コンテキスト>/<機能>/{en,ja}.json` に置き（ベースは英語）、`Interface.Catalog.<コンテキスト>.<機能>` のラッパーが haraglide の dispatcher 生成関数を言語（`Interface.Catalog.Language`）で引く。機能の文言が多ければ、ラッパーの下位モジュールと同じ名前のフォルダに分ける（例：`messages/cli/sync/conflict/`）。訳し漏れ・余分なキー・パラメータ不一致は生成時のエラーになる。ある言語に文言がないとき、黙って別の言語で表示することはない（未訳は `$fallback` の明示宣言だけを許すが、現行カタログでは使わない）。
- **Controller・Presenter・View と Interface 直下の Forms・Maintenance・Tui には文字列・文字のリテラルを書かない。** 文言は Catalog ラッパーから、入力する語（`yes`・`purchase` などの選択肢と既定値）は `Interface.Catalog.Token` から取る。CLI オプション名・環境変数名の構文リテラルだけ許容する。この規則はテスト（`Interface.LiteralSpec`）で検査する。Catalog 配下（生成スプライスとラッパー）と Cli（構文の定義）・Preferences（保存形式のキー）は検査対象外。
- 言語決定は入口で一度だけ行う：保存済み設定があればそれを優先し、なければ環境（`OWL_LANG`、`LANG`、`LC_ALL`）から haraglide の `resolveLocale` で解決し、最後は英語（`Interface.Preferences.resolveLanguage`）。CLI・TUI・起動失敗の表示はすべて同じ経路を通る。設定ファイルが読めないときは知らせてから既定値（言語は環境由来）を使う。
- 入力する語・識別子・記録の内容は言語に依存させない。言語を変えても同じ語で入力でき、帳簿の記録は変わらない。財務諸表の科目ではない行（当期純損益・繰越利益）は、報告書に残す名前を変えず、画面では行の種類（`DerivedLine`）から言語ごとの名前を引く。入力欄は表示名ではなく機能ごとの型（`BookField`・`TransactionField`・`ReversalField`）で識別する。エラーコード・規則名・CLI 書式も言語によらない。
- 金額・日付・短縮 ID 等の整形は表示層の責務で、整形済み文字列（または数値）を型付きパラメータとして渡す。ドメイン層に haraglide 依存を持ち込まない。
- 採らなかった方式：shakespeare-i18n（文言がない言語を別の言語に黙って置き換える。依存が重い）、hgettext（C の libintl に依存し、Windows での導入が重い。メッセージが型付きでない）、i18n（実行時に .po を読む。型付きでない）、言語ごとの全域関数の手書き（訳し漏れ検出が `-Wall` 警告止まりで、翻訳者がコードを触る必要がある）。

### 11.7.3. 処理時間の表示

操作を終えたら、右下の処理中の行を完了の行に変え、処理の名前・かかった秒数（照会なら件数も）を示す（UX-020）。例：「取引の記録 · 0.12 秒」「探索検索 300 件 · 0.04 秒」。名前は成功・失敗によらない名詞にし、結果は通知（成功・失敗の表示）に任せる。秒数は小数第 2 位までに丸める。完了の行は通信の行と同じく時間とともに薄くなって消え（秒数は 11.7.2 の設定）、処理中の行と同じ区画に置く。文言は `Interface.Catalog.Activity`、秒数の書式は `Interface.Presenter.Activity` が持つ。

処理時間は会計業務の要件ではなく表示のための値なので、ドメイン層・アプリケーション層に計測を持ち込まない。帳簿に記録せず、同期せず、ログにも出さない。値は処理の名前・件数・時間だけで、記録の内容を含まない。

- **全体の時間**：計測の関数は一つだけ置く（`Infrastructure.Timing.timed :: NFData a => IO a -> IO (a, Elapsed)`）。時計は基盤層の責務なのでここに置き、単調な時計（base の `GHC.Clock.getMonotonicTimeNSec`）を使う。記録日時に使う時計とは別物で、壁時計の巻き戻しに影響されない。TUI の遷移（`Tui.transitWith`）が、ユースケースや照会の呼び出しをこの関数で囲む。関数は `Infrastructure.OpenBook` から再公開し、プレゼンテーション層は基盤層の他のモジュールを import しない。
- **遅延評価**：`timed` は結果を `evaluate . force`（deepseq）で最後まで評価してから時計を止める。そうしないと、計算の一部が計測の後（表示のとき）に行われ、短く見える。TUI の遷移（`Tui.transitWith`）が測るのは、遷移の IO（読込・ユースケース・保存・照会の問い合わせ）と、返す件数の評価までとする。レスポンス DTO・読み取りモデルに `NFData` を導出してドメインの型まで連ねることはせず、画面の状態に当てる関数の中で行う表示用の値の組み立ては、描くときに行われる（測る範囲に含めない）。
- **内訳**：Canonical Store の読み込み（読み出し・復号・署名の検証、`Reading`）と保存（`Saving`）は基盤層が段階ごとに測り、受け皿（`Infrastructure.Timing` の `TimingSink`）に書く。受け皿は開いた帳簿（`OpenBook` の `openedTiming`）が持ち、開き直しても引き継ぐ（`reopenBook`）。TUI の遷移は、終わったら受け皿から取り出して空にする（`drainTimings`）。アプリケーション層とドメイン層は知らない。照会の問い合わせ（探索検索、`Querying`）はプレゼンテーション層が `measure` で囲む。イベントの再生は遅延評価で、状態を使うまで計算が終わらないため測らない（読込の時間に再生は含まれない）。完了の行には、測った段階だけを括弧で添える（例：「· 0.12 秒（読込 0.03 · 保存 0.08）」）。測っていない部分を推定で埋めない。
- hushway が送る通信の出来事（9.9.4 の `Telemetry`）とは別の概念で、型も表示の区画も混ぜない。

### 11.7.4. サインインと主体の表示（P1）

利用者の本人確認（6.25）の画面。文言は `Catalog.Actor.*` に置く。

- **起動時**：端末の利用者設定に既定の Actor があり、その Actor がパスキーを持ち、有効なセッションがなければ、帳簿を開いた後にサインインの画面を重ねる。QR（`Infrastructure.Passkey` から受け取った行列を View が描く）と、スマートフォンの進捗（QR を読み取るのを待っている・近くにある・つながった）を示す。`Esc` で、どの段階でも飛ばせる。飛ばしたとき・本人確認ができないときは理由を示し、`Registered` のまま仕訳の一覧に進む。
- **見出し**：画面の上部に、今の主体と種類を常に示す（「山田（サインイン中・18:30 まで）」「山田（本人確認なし）」「owner（名乗り）」）。種類の違いを色だけで示さない。期限が過ぎたら、見出しを「本人確認なし」に戻して知らせる（サインインが続いているように見せない）。
- **承認**：承認を求める操作の確定で、同じ QR の画面を重ね、何を承認するか（確定するイベントの種類）を示す。今の画面にあるフォームには、`ApprovalRequired` で承認が必須になる操作（6.25.5 の表）はないが、確定の入口は CLI と共通なので、該当する操作が増えても同じ画面で承認を求める。中断・拒否・時間切れは、理由を区別して示し、確定しない（AU5）。
- **キー**：仕訳の一覧から `i` でサインイン、`o` でサインアウト。キー案内は他の画面と同じく受理キーから作る。
- 設定（11.7.2）に、既定の Actor・起動時にサインインを求めるか・セッションの長さ（最大 12 時間）・TUI の終了でサインアウトするかを置く。端末ごとの値で、帳簿に記録しない。
- 待つ間も画面は止まらない。確認は遷移のスレッドが待ち、`Esc` は本人確認の通信だけを止める（確定の保存の途中では中断しない）。QR は標準出力に書かず画面の一部として、テーマによらず白地に黒で描く。進み具合と `Esc` の案内は QR の上に置き、QR が収まらない低い端末でも、端末を広げることと抜け方が分かるようにする。

### 11.7.5. 探索検索の画面

画面を開くと、探索検索の索引の準備を裏で始める（要件定義 FR-SRH-013）。記帳の操作は待たせない。

- 準備：`Interface.Tui.Explore` の索引の準備のスレッド（`indexing`）が、開いた帳簿の射影（`Query.ExploratorySearch.projectDocuments`）を、起動の組み立てが渡す `Indexer`（`Infrastructure.Shittaka.withSearch`）に渡す。準備の間は、右下の処理中の区画（11.7.1）に「探索検索の索引を準備中 加えた件数/対象の件数」をスピナーとともに出す。遷移の待ちと違い、キーは受け付ける。shittaka の準備完了（`Ready`）を受けたら行を消し、問い合わせの口を画面に渡す。
- 開く：仕訳の一覧で `/`。準備完了の前は開かず、準備中であることと進み具合を知らせる。準備に失敗していれば理由と、記帳と法定の検索は使えることを知らせる（FR-SRH-007）。索引にした射影が今の帳簿の射影と違えば（作り直しの知らせが届く前）、準備中として扱う（FR-SRH-006）。
- 画面：探す言葉の欄（1 行）と、その下に結果。Enter で検索し（遷移の待ちとして「探索検索中」を出す）、Esc で一覧に戻る。結果は `owl explore` と同じく、近似であること・鮮度（索引がこの帳簿の記録 N 件を反映していること）・候補（種別・短縮 ID・類似度・冒頭）の順に示す。候補は表示の前に今の射影と照合する。件数の上限は `owl explore` の既定と同じ 10。
- 作り直し：入力欄の送信で帳簿が変わり、射影も変わったら、索引の準備のスレッドに新しい射影を渡す。スレッドは開いていた口を閉じ（shittaka は索引を消して終わる）、新しい射影で準備をやり直す。
- 閉じる：画面を閉じるときは、索引の準備のスレッドが止まるのを待たない（shittaka の答えを待つ読み込みは中断できないため）。owl が終われば口が閉じ、shittaka は索引を消して終わる。

### 11.7.6. フィードの画面（P1、未実装）

- 仕訳の一覧から開く。1 件を 2 行で示す：1 行目は日時・主体・一文、2 行目は端末・理由・残りの変更の件数。日付が変わるところに見出しを置く。並びは前後関係で決まるので（6.14.5 の FD2）、後から届いた記録では日付が前後することがある。そのときも並べ替えず、同じ日付の見出しをもう一度置く。
- `Enter` で件を開き、含まれるすべての変更と関わった記録を示す。記録を選ぶと、既存の説明の画面（`View.Traceability.Browse`）に移る。`Esc` で同じ件を選んだ一覧に戻る。
- 未確認の件は記号と語で示し、色だけで区別しない（UX-009）。確認済みにするのは明示した操作だけとする。
- 自動の統合は 1 行に畳むが、省かない。
- 絞り込みは利用者・種類・期間。絞り込みの内容と隠した件数を見出しに示す。
- 見えている範囲の文だけを組み立てる（件数とともに画面の描画が遅くならないようにする）。
- 開くキーは、実装のときに既存の割当てと衝突しないものを選び、案内はキーの一覧から作る（UX-021）。

## 11.8. 表と系譜の閲覧（P2、未実装）

`owl view [TABLE] [--filter COLUMN=VALUE]... [--text TEXT] [--sort COLUMN[:asc|desc]] [--limit N] [--offset N] [--visual] [--book DIR]` とする。既定は CLI の表で、待ち受けを作らない。`--visual` のときだけ、`127.0.0.1` の空きポートで待ち受け、同じ端末のブラウザを開く。前面の操作とし、Ctrl+C、期限、帳簿を閉じる操作、プロセスの終了で待ち受けとセッションを終わらせる。

表、列、絞り込み、並び替えは宣言されたものだけを受け付ける。CLI の表とブラウザ表示は、同じ読み取りモデル、導出位置、分類と秘匿、状態の語を使う。認証、宛先と出所の検査、内容防御、画面部品、脅威と残る危険は第16章に定める。
