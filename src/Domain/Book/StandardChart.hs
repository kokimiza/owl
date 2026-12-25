-- | 付録A「jp-corporation」の法人向け初期科目。
module Domain.Book.StandardChart
    ( standardAccountCount
    , standardAccountCommands
    , StandardGroup (..)
    , findStandardGroup
    )
where

import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book.Account
    ( AccountCommand (AddAccount)
    , AccountId
    , AccountType (..)
    , ChartState
    , NewAccount (..)
    , accountId
    , deriveSubtree
    , findAccountByCode
    )


data DefaultAccount = DefaultAccount Text Text (Maybe AccountType) Bool Bool Bool Bool


-- | 標準勘定科目の数（付録 A）。帳簿を作るときに、この数だけ識別子を割り当てる。
standardAccountCount :: Int
standardAccountCount = length defaults


standardAccountCommands :: [AccountId] -> Maybe [AccountCommand]
standardAccountCommands allocated = traverse make defaults
    where
        ids = Map.fromList (zip [code | DefaultAccount code _ _ _ _ _ _ <- defaults] allocated)
        make (DefaultAccount code name kind leaf contra open reconcilable) = do
            i <- Map.lookup code ids
            parent <- case kind of
                Just _ -> Just Nothing
                Nothing ->
                    Just
                        <$> listToMaybe
                            [ parentId
                            | parentCode <- reverse (T.inits (T.dropEnd 1 code))
                            , Just parentId <- [Map.lookup parentCode ids]
                            ]
            pure (AddAccount i (NewAccount code name parent kind leaf contra open reconcilable))


-- | 標準勘定科目の集計科目のうち、表示区分として使うもの。
data StandardGroup = CashAndEquivalents | TradeReceivables | TradePayables
    deriving stock (Bounded, Enum, Eq, Show)


-- | 表示区分に属する科目。利用者がその集計科目の下に足した科目も含む。
findStandardGroup :: StandardGroup -> ChartState -> Set AccountId
findStandardGroup group chart = foldMap ((`deriveSubtree` chart) . accountId) (findAccountByCode groupCode chart)
    where
        groupCode = case group of
            CashAndEquivalents -> "101"
            TradeReceivables -> "102"
            TradePayables -> "201"


defaults :: [DefaultAccount]
defaults =
    [ DefaultAccount "1" "資産" (Just Asset) False False False False
    , DefaultAccount "10" "流動資産" Nothing False False False False
    , DefaultAccount "101" "現金及び現金同等物" Nothing False False False False
    , DefaultAccount "1011" "現金" Nothing True False False False
    , DefaultAccount "1012" "普通預金" Nothing True False False True
    , DefaultAccount "102" "営業債権及びその他の債権" Nothing False False False False
    , DefaultAccount "1021" "売掛金" Nothing True False True False
    , DefaultAccount "1022" "未収入金" Nothing True False True False
    , DefaultAccount "103" "その他の流動資産" Nothing False False False False
    , DefaultAccount "1031" "前払金" Nothing True False True False
    , DefaultAccount "1032" "前払費用" Nothing True False False False
    , DefaultAccount "1033" "仮払金" Nothing True False True False
    , DefaultAccount "11" "非流動資産" Nothing False False False False
    , DefaultAccount "111" "有形固定資産" Nothing False False False False
    , DefaultAccount "1111" "工具器具備品" Nothing True False False False
    , DefaultAccount "1112" "車両運搬具" Nothing True False False False
    , DefaultAccount "1119" "減価償却累計額" Nothing True True False False
    , DefaultAccount "2" "負債" (Just Liability) False False False False
    , DefaultAccount "20" "流動負債" Nothing False False False False
    , DefaultAccount "201" "営業債務及びその他の債務" Nothing False False False False
    , DefaultAccount "2011" "買掛金" Nothing True False True False
    , DefaultAccount "2012" "未払金" Nothing True False True False
    , DefaultAccount "2013" "未払費用" Nothing True False False False
    , DefaultAccount "2014" "預り金" Nothing True False False False
    , DefaultAccount "202" "借入金（流動）" Nothing False False False False
    , DefaultAccount "2021" "短期借入金" Nothing True False False False
    , DefaultAccount "203" "その他の流動負債" Nothing False False False False
    , DefaultAccount "2031" "前受金" Nothing True False True False
    , DefaultAccount "2032" "仮受金" Nothing True False True False
    , DefaultAccount "21" "非流動負債" Nothing False False False False
    , DefaultAccount "211" "借入金（非流動）" Nothing False False False False
    , DefaultAccount "2111" "長期借入金" Nothing True False False False
    , DefaultAccount "3" "純資産" (Just Equity) False False False False
    , DefaultAccount "30" "株主資本" Nothing False False False False
    , DefaultAccount "3001" "資本金" Nothing True False False False
    , DefaultAccount "3002" "資本剰余金" Nothing True False False False
    , DefaultAccount "3003" "利益剰余金" Nothing True False False False
    , DefaultAccount "3004" "過年度修正" Nothing True False False False
    , DefaultAccount "4" "収益" (Just Income) False False False False
    , DefaultAccount "40" "売上収益" Nothing False False False False
    , DefaultAccount "4001" "売上高" Nothing True False False False
    , DefaultAccount "41" "その他の収益" Nothing False False False False
    , DefaultAccount "4101" "雑収入" Nothing True False False False
    , DefaultAccount "4102" "固定資産売却益" Nothing True False False False
    , DefaultAccount "5" "費用" (Just Expense) False False False False
    , DefaultAccount "50" "売上原価" Nothing False False False False
    , DefaultAccount "5001" "仕入高" Nothing True False False False
    , DefaultAccount "51" "販売費及び一般管理費" Nothing False False False False
    , DefaultAccount "5101" "租税公課" Nothing True False False False
    , DefaultAccount "5102" "荷造運賃" Nothing True False False False
    , DefaultAccount "5103" "水道光熱費" Nothing True False False False
    , DefaultAccount "5104" "旅費交通費" Nothing True False False False
    , DefaultAccount "5105" "通信費" Nothing True False False False
    , DefaultAccount "5106" "広告宣伝費" Nothing True False False False
    , DefaultAccount "5107" "接待交際費" Nothing True False False False
    , DefaultAccount "5108" "損害保険料" Nothing True False False False
    , DefaultAccount "5109" "修繕費" Nothing True False False False
    , DefaultAccount "5110" "消耗品費" Nothing True False False False
    , DefaultAccount "5111" "減価償却費" Nothing True False False False
    , DefaultAccount "5112" "外注工賃" Nothing True False False False
    , DefaultAccount "5113" "地代家賃" Nothing True False False False
    , DefaultAccount "5114" "支払手数料" Nothing True False False False
    , DefaultAccount "5199" "雑費" Nothing True False False False
    , DefaultAccount "52" "金融費用" Nothing False False False False
    , DefaultAccount "5201" "支払利息" Nothing True False False False
    , DefaultAccount "53" "その他の費用" Nothing False False False False
    , DefaultAccount "5301" "固定資産除売却損" Nothing True False False False
    ]
