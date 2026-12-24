{- | 申告に関わる書類の欄と勘定科目の対応（設計書 6.19.6、FR-RUL-007）。

対応を付けるのは、様式に印刷された欄の名前と科目の名前が同じ場合と、国税庁の「書き方」の説明から
対応が読み取れる場合だけである。どちらでもない科目は未確定のままにし、推測で欄に当てはめない。
-}
module Query.FilingForm
    ( FilingForm (..)
    , FormField (..)
    , FormSource (..)
    , formSources
    , findFormField
    , coversYear
    )
where

import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountType (..))


-- | 欄の対応を一次資料で確かめた書類（どちらも一般用）。
data FilingForm = BlueReturnForm | IncomeExpenseForm | AccountBreakdownForm
    deriving stock (Bounded, Enum, Eq, Show)


-- | 様式の欄。'fieldLabel' は様式での場所と名前。
data FormField = FormField {
    fieldLabel :: Text
    , fieldBasis :: Text
    -- ^ 対応の根拠
    }
    deriving stock (Eq, Show)


data FormSource = FormSource {
    sourceTitle :: Text
    , sourceUrl :: Text
    , sourceCheckedOn :: Text
    }
    deriving stock (Eq, Show)


-- | 欄の名前と番号を確かめた様式と書き方。
formSources :: FilingForm -> [FormSource]
formSources = \case
    BlueReturnForm ->
        [ source
            "令和　年分所得税青色申告決算書（一般用）（令和八年分以降用）"
            "https://www.nta.go.jp/taxes/shiraberu/shinkoku/yoshiki/01/shinkokusho/pdf/r08/10.pdf"
        , source
            "令和８年分 青色申告決算書の書き方"
            "https://www.nta.go.jp/taxes/shiraberu/shinkoku/tebiki/2026/pdf/037.pdf"
        ]
    IncomeExpenseForm ->
        [ source
            "令和　年分収支内訳書（一般用）（令和八年分以降用）"
            "https://www.nta.go.jp/taxes/shiraberu/shinkoku/yoshiki/01/shinkokusho/pdf/r08/05.pdf"
        , source
            "令和８年分 収支内訳書の書き方"
            "https://www.nta.go.jp/taxes/shiraberu/shinkoku/tebiki/2026/pdf/034.pdf"
        ]
    AccountBreakdownForm ->
        [ source
            "勘定科目内訳明細書の標準フォーム等（令和６年３月１日以後終了事業年度分）"
            "https://www.e-tax.nta.go.jp/hojin/gimuka/csv_jyoho2_meisai_20240325a.htm"
        ]
    where
        source title url = FormSource title url "2026-12-24"


-- | 確かめた様式を使う年分か（令和 8 年分以降用）。それより前の年分は、欄の番号が違うことがあるので対応を付けない。
coversYear :: Integer -> Bool
coversYear = (>= 2026)


findFormField :: FilingForm -> AccountType -> Text -> Maybe FormField
findFormField form kind accountName = case (form, kind) of
    (BlueReturnForm, Income) -> Map.lookup accountName blueIncome
    (BlueReturnForm, Expense) -> Map.lookup accountName blueExpense
    (BlueReturnForm, _) -> Map.lookup accountName blueBalance
    (IncomeExpenseForm, Income) -> Map.lookup accountName plainIncome
    (IncomeExpenseForm, Expense) -> Map.lookup accountName plainExpense
    (IncomeExpenseForm, _) -> Nothing
    (AccountBreakdownForm, _) -> Map.lookup accountName breakdown


sameName :: Text
sameName = "様式の欄の名前と科目の名前が同じ"


named :: Text -> [(Text, Text)] -> [(Text, FormField)]
named section fields =
    [(label, FormField (section <> " " <> number <> " " <> label) sameName) | (label, number) <- fields]


blueIncome :: Map.Map Text FormField
blueIncome =
    Map.fromList
        [ ("売上高", FormField sales "様式の欄「売上（収入）金額」に当たる科目")
        , ("雑収入", FormField sales "様式の欄の名前に「雑収入を含む」とある")
        ]
    where
        sales = "損益計算書 ① 売上（収入）金額（雑収入を含む）"


blueExpense :: Map.Map Text FormField
blueExpense =
    Map.fromList $
        [ ("仕入高", FormField "損益計算書 ③ 仕入金額（製品製造原価）" "様式の欄「仕入金額」に当たる科目")
        , ("支払利息", interest "損益計算書 ㉒ 利子割引料")
        ]
            <> named
                "損益計算書"
                [ ("租税公課", "⑧")
                , ("荷造運賃", "⑨")
                , ("水道光熱費", "⑩")
                , ("旅費交通費", "⑪")
                , ("通信費", "⑫")
                , ("広告宣伝費", "⑬")
                , ("接待交際費", "⑭")
                , ("損害保険料", "⑮")
                , ("修繕費", "⑯")
                , ("消耗品費", "⑰")
                , ("減価償却費", "⑱")
                , ("福利厚生費", "⑲")
                , ("給料賃金", "⑳")
                , ("外注工賃", "㉑")
                , ("利子割引料", "㉒")
                , ("地代家賃", "㉓")
                , ("貸倒金", "㉔")
                , ("雑費", "㉛")
                , ("専従者給与", "㊳")
                ]


-- | 貸借対照表の欄は、期首と期末の欄コードを添える。
blueBalance :: Map.Map Text FormField
blueBalance =
    Map.fromList $
        [ (label, FormField ("貸借対照表 " <> label <> "（期首 " <> opening <> "・期末 " <> closing <> "）") sameName)
        | (label, opening, closing) <-
            [ ("現金", "G01", "G25")
            , ("当座預金", "G02", "G26")
            , ("定期預金", "G03", "G27")
            , ("その他の預金", "G04", "G28")
            , ("受取手形", "G05", "G29")
            , ("売掛金", "G06", "G30")
            , ("有価証券", "G07", "G31")
            , ("棚卸資産", "G08", "G32")
            , ("前払金", "G09", "G33")
            , ("貸付金", "G10", "G34")
            , ("建物", "G11", "G35")
            , ("建物附属設備", "G12", "G36")
            , ("機械装置", "G13", "G37")
            , ("車両運搬具", "G14", "G38")
            , ("工具器具備品", "G15", "G39")
            , ("土地", "G16", "G40")
            , ("支払手形", "G50", "G73")
            , ("買掛金", "G51", "G74")
            , ("借入金", "G52", "G75")
            , ("未払金", "G53", "G76")
            , ("前受金", "G54", "G77")
            , ("預り金", "G55", "G78")
            , ("貸倒引当金", "G63", "G86")
            , ("元入金", "G71", "G95")
            ]
        ]
            <> [ ("事業主貸", FormField "貸借対照表 事業主貸（期末 G48）" sameName)
               , ("事業主借", FormField "貸借対照表 事業主借（期末 G94）" sameName)
               ]


plainIncome :: Map.Map Text FormField
plainIncome =
    Map.fromList
        [ ("売上高", FormField "収入金額 ① 売上（収入）金額" "様式の欄「売上（収入）金額」に当たる科目")
        , ("家事消費", FormField "収入金額 ② 家事消費" sameName)
        ,
            ( "雑収入"
            , FormField "収入金額 ③ その他の収入" "書き方：空箱の売却代金やリベートなどの収入、助成金等を記入する欄"
            )
        ]


plainExpense :: Map.Map Text FormField
plainExpense =
    Map.fromList $
        [ ("仕入高", FormField "売上原価 ⑥ 仕入金額（製品製造原価）" "様式の欄「仕入金額」に当たる科目")
        , ("支払利息", interest "経費 ⑯ 利子割引料")
        ]
            <> named
                "経費"
                [ ("給料賃金", "⑪")
                , ("外注工賃", "⑫")
                , ("減価償却費", "⑬")
                , ("貸倒金", "⑭")
                , ("地代家賃", "⑮")
                , ("利子割引料", "⑯")
                , ("租税公課", "イ")
                , ("荷造運賃", "ロ")
                , ("水道光熱費", "ハ")
                , ("旅費交通費", "ニ")
                , ("通信費", "ホ")
                , ("広告宣伝費", "ヘ")
                , ("接待交際費", "ト")
                , ("損害保険料", "チ")
                , ("修繕費", "リ")
                , ("消耗品費", "ヌ")
                , ("福利厚生費", "ル")
                , ("雑費", "レ")
                ]


interest :: Text -> FormField
interest label = FormField label "収支内訳書の書き方：利子割引料の具体例に「借入金の利子」とある"


-- | 勘定科目内訳明細書は科目ごとの内訳書で、様式の名前に対象の科目が書かれている。
breakdown :: Map.Map Text FormField
breakdown =
    Map.fromList
        [ (accountName, FormField formName "内訳書の名前に対象の科目が書かれている")
        | (formName, accountNames) <-
            [ ("預貯金等の内訳書", ["現金", "当座預金", "普通預金", "定期預金", "その他の預金"])
            , ("受取手形の内訳書", ["受取手形"])
            , ("売掛金（未収入金）の内訳書", ["売掛金", "未収入金"])
            , ("仮払金（前渡金）の内訳書", ["仮払金", "前渡金"])
            , ("貸付金及び受取利息の内訳書", ["貸付金", "受取利息"])
            , ("棚卸資産の内訳書", ["棚卸資産", "商品", "製品", "半製品", "仕掛品", "原材料", "貯蔵品"])
            , ("有価証券の内訳書", ["有価証券"])
            , ("固定資産（土地、土地の上に存する権利及び建物）の内訳書", ["土地", "建物"])
            , ("支払手形の内訳書", ["支払手形"])
            , ("買掛金（未払金・未払費用）の内訳書", ["買掛金", "未払金", "未払費用"])
            , ("仮受金（前受金・預り金）の内訳書", ["仮受金", "前受金", "預り金"])
            , ("借入金及び支払利子の内訳書", ["借入金", "支払利息", "支払利子"])
            , ("地代家賃等の内訳書", ["地代家賃"])
            , ("雑益、雑損失等の内訳書", ["雑収入", "雑損失"])
            ]
        , accountName <- accountNames
        ]
