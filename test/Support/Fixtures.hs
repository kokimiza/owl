-- | テストデータビルダー。識別子は整数から決定論的に作る（10.3：固定識別子列）。
module Support.Fixtures where

import Data.Either (fromRight)
import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.UUID.Types qualified as UUID

import Domain.Book.Account
import Domain.Shared.Id
import Domain.Shared.Money
import Domain.Shared.Reason

import Domain.Master.Counterparty qualified as Counterparty


-- | 帳簿を検査する時刻。検証のデータの記録（2027-03-01）と同じ日の昼。
checkedNow :: UTCTime
checkedNow = UTCTime (fromGregorian 2027 3 1) 43200


mkId :: Int -> Id k
mkId n = Id (UUID.fromWords64 0x0195000000007000 (0x8000000000000000 + fromIntegral n))


aid :: Int -> AccountId
aid = mkId


reason :: Text -> Reason
reason = fromRight (error "fixture reason") . mkReason


why :: Reason
why = reason "test"


yen :: Integer -> Money
yen = Money JPY


pos :: Integer -> Positive
pos = fromRight (error "fixture amount must be > 0") . mkPositive . yen


day :: Integer -> Int -> Int -> Day
day = fromGregorian


-- | 失敗理由の一覧に指定のエラーが含まれること。
shouldRejectWith :: (Eq e, Show a, Show e) => Either [e] a -> e -> Expectation
shouldRejectWith (Left es) e = es `shouldContain` [e]
shouldRejectWith (Right a) e = expectationFailure ("expected rejection " <> show e <> " but accepted: " <> show a)


shouldAccept :: Show e => Either e a -> Expectation
shouldAccept (Left e) = expectationFailure ("expected acceptance but rejected: " <> show e)
shouldAccept (Right _) = pure ()


{- | 固定のテストデータを組み立てるときに、必ず得られるはずの値。得られなければ、呼んだ場所を示して止める。
検証の対象（テストする関数の結果）には使わない。それは 'expectJust' で確かめ、テストの失敗として報告する。
-}
assured :: HasCallStack => Maybe a -> a
assured = fromMaybe (error "fixture: expected a value, got Nothing")


-- | 検証の対象が値を返すこと。返さなければ、何が得られなかったかを示してテストを落とす。
expectJust :: HasCallStack => String -> Maybe a -> IO a
expectJust what = maybe (expectationFailure ("expected " <> what <> ", got Nothing") *> fail what) pure


-- | 列の最後の要素。空なら、何が空だったかを示してテストを落とす。
lastOf :: HasCallStack => String -> [a] -> IO a
lastOf what = expectJust ("the last of " <> what) . fmap snd . unsnoc


-- | 検証の対象が成功すること。失敗なら、その理由を示してテストを落とす。
expectRight :: (HasCallStack, Show e) => String -> Either e a -> IO a
expectRight what = either (\e -> expectationFailure ("expected " <> what <> ", got " <> show e) *> fail what) pure


-- 標準科目（付録A）の一部 -------------------------------------------------

assetsRoot, liabilitiesRoot, equityRoot, incomeRoot, expensesRoot :: AccountId
assetsRoot = aid 1
liabilitiesRoot = aid 2
equityRoot = aid 3
incomeRoot = aid 4
expensesRoot = aid 5


currentAssets, cashGroup, ppeGroup, payablesGroup, sgaGroup, ownerGroup :: AccountId
currentAssets = aid 10
cashGroup = aid 101
ppeGroup = aid 111
payablesGroup = aid 201
sgaGroup = aid 51
ownerGroup = aid 30


bank, equipment, accumDep, payable, supplies, ownerDraw, sales :: AccountId
bank = aid 1012
equipment = aid 1111
accumDep = aid 1119
payable = aid 2012
supplies = aid 5110
ownerDraw = aid 3002
sales = aid 4001


root :: Text -> AccountType -> NewAccount
root c e = NewAccount c c Nothing (Just e) False False False False


group' :: Text -> AccountId -> NewAccount
group' c p = NewAccount c c (Just p) Nothing False False False False


leaf :: Text -> AccountId -> NewAccount
leaf c p = NewAccount c c (Just p) Nothing True False False False


-- | 標準科目の一部を追加するコマンド列。
standardChart :: [AccountCommand]
standardChart =
    [ AddAccount assetsRoot (root "1" Asset)
    , AddAccount liabilitiesRoot (root "2" Liability)
    , AddAccount equityRoot (root "3" Equity)
    , AddAccount incomeRoot (root "4" Income)
    , AddAccount expensesRoot (root "5" Expense)
    , AddAccount currentAssets (group' "10" assetsRoot)
    , AddAccount cashGroup (group' "101" currentAssets)
    , AddAccount bank ((leaf "1012" cashGroup) {naReconcilable = True})
    , AddAccount ppeGroup (group' "111" assetsRoot)
    , AddAccount equipment (leaf "1111" ppeGroup)
    , AddAccount accumDep ((leaf "1119" ppeGroup) {naContra = True})
    , AddAccount payablesGroup (group' "201" liabilitiesRoot)
    , AddAccount payable ((leaf "2012" payablesGroup) {naOpenItem = True})
    , AddAccount ownerGroup (group' "30" equityRoot)
    , AddAccount ownerDraw ((leaf "3002" ownerGroup) {naContra = True})
    , AddAccount sales (leaf "4001" incomeRoot)
    , AddAccount sgaGroup (group' "51" expensesRoot)
    , AddAccount supplies (leaf "5110" sgaGroup)
    ]


-- | コマンド列を順に適用した科目表。途中で拒否されたらテスト失敗。
chartFrom :: [AccountCommand] -> ChartState
chartFrom = foldl' step emptyChart
    where
        step c cmd = case decide (const unused) cmd c of
            Right ev -> applyEvent c ev
            Left es -> error ("fixture command rejected: " <> show es)


stdChart :: ChartState
stdChart = chartFrom standardChart


unused :: AccountUsage
unused = AccountUsage {balanceIsZero = True, hasOpenItems = False}


supplierInput :: Counterparty.CounterpartyInput
supplierInput =
    Counterparty.CounterpartyInput
        "機材商事"
        Nothing
        Nothing
        (Just "月末締め翌月末払い")
        Nothing
        (Counterparty.Supplier :| [])


-- | コマンドを順に適用した取引先の状態。拒否されたコマンドは反映しない（拒否は各 Spec で検証する）。
counterpartiesFrom :: [Counterparty.CounterpartyCommand] -> Counterparty.CounterpartyState
counterpartiesFrom = foldl' step Counterparty.emptyCounterparties
    where
        step s c = foldl' Counterparty.applyEvent s (fromRight [] (Counterparty.decide c s))
