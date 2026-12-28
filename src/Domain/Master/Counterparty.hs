{- | 取引先（Master、設計書 6.23.2）。

'Counterparty' と 'CounterpartyState' の構成子は公開しない。取引先の状態を変えられるのは
'decide' が検証して返した 'CounterpartyEvent' を 'applyEvent' することだけである。
無効化は削除ではなく、過去の記録からの参照は解決できる（MS4）。
-}
module Domain.Master.Counterparty
    ( CounterpartyId
    , InvoiceRegistrationNumber
    , mkInvoiceRegistrationNumber
    , registrationNumberText
    , CounterpartyRole (..)
    , CounterpartyInput (..)
    , namedCounterparty
    , CounterpartyStatus (..)
    , Counterparty
    , counterpartyId
    , counterpartyContent
    , counterpartyStatus
    , isActive
    , CounterpartyState
    , emptyCounterparties
    , findCounterparty
    , findAllCounterparties
    , CounterpartyProblem (..)
    , findCounterpartyProblem
    , findCounterpartyProblemOn
    , findUsableCounterpartiesNamed
    , findLookAlikeCounterparties
    , CounterpartyCommand (..)
    , CounterpartyEvent (..)
    , CounterpartyError (..)
    , decide
    , commandOf
    , applyEvent
    )
where

import Data.Char (isDigit)
import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Shared.Id
import Domain.Shared.Occasion
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, failure, toEither)


type CounterpartyId = Id 'KCounterparty


-- | 適格請求書発行事業者の登録番号の形式（MS7）。実在性・有効期間は表さない。
newtype InvoiceRegistrationNumber = InvoiceRegistrationNumber Text
    deriving stock (Data, Eq, Generic, Ord, Show)


mkInvoiceRegistrationNumber :: Text -> Maybe InvoiceRegistrationNumber
mkInvoiceRegistrationNumber raw = case T.uncons raw of
    Just ('T', digits) | T.length digits == 13, T.all isDigit digits -> Just (InvoiceRegistrationNumber raw)
    _ -> Nothing


registrationNumberText :: InvoiceRegistrationNumber -> Text
registrationNumberText (InvoiceRegistrationNumber t) = t


data CounterpartyRole = Customer | Supplier | Other
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 利用者が入力する取引先の内容。
data CounterpartyInput = CounterpartyInput {
    counterpartyName :: Text
    , counterpartyKana :: Maybe Text
    , counterpartyRegistration :: Maybe InvoiceRegistrationNumber
    , counterpartyPaymentTerms :: Maybe Text
    -- ^ 支払条件（例：月末締め翌月末払い）
    , counterpartyInvoiceCheckedOn :: Maybe Day
    -- ^ 適格請求書発行事業者であることを確認した日。未確認なら 'Nothing'
    , counterpartyRoles :: NonEmpty CounterpartyRole
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 名称だけが分かっている取引先。取引の記録と同時に登録するときに使う（設計書 6.23.2）。
namedCounterparty :: Text -> CounterpartyInput
namedCounterparty name = CounterpartyInput name Nothing Nothing Nothing Nothing (Other :| [])


data CounterpartyStatus = Active | Inactive Reason
    deriving stock (Data, Eq, Generic, Show)


data Counterparty = Counterparty {
    counterpartyId :: CounterpartyId
    , counterpartyContent :: CounterpartyInput
    , counterpartyStatus :: CounterpartyStatus
    }
    deriving stock (Data, Eq, Generic, Show)


newtype CounterpartyState = CounterpartyState (Map CounterpartyId Counterparty)
    deriving stock (Data, Eq, Generic, Show)


-- | 新しい記録から参照できない理由（MS4・J13）。
data CounterpartyProblem = UnknownCounterparty | InactiveCounterparty
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyCommand
    = RegisterCounterparty CounterpartyId CounterpartyInput
    | ChangeCounterparty CounterpartyId CounterpartyInput Reason
    | DeactivateCounterparty CounterpartyId Reason
    | ReactivateCounterparty CounterpartyId Reason
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyEvent
    = CounterpartyRegistered CounterpartyId CounterpartyInput
    | CounterpartyChanged CounterpartyId CounterpartyInput Reason
    | CounterpartyDeactivated CounterpartyId Reason
    | CounterpartyReactivated CounterpartyId Reason
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyError
    = DuplicateCounterpartyId CounterpartyId
    | CounterpartyNotFound CounterpartyId
    | BlankCounterpartyName
    | BlankCounterpartyKana
    | BlankCounterpartyPaymentTerms
    | DuplicateCounterpartyRole CounterpartyRole
    | CounterpartyUnchanged CounterpartyId
    | CounterpartyAlreadyInactive CounterpartyId
    | CounterpartyAlreadyActive CounterpartyId
    deriving stock (Data, Eq, Generic, Show)


isActive :: Counterparty -> Bool
isActive = (== Active) . counterpartyStatus


emptyCounterparties :: CounterpartyState
emptyCounterparties = CounterpartyState Map.empty


findCounterparty :: CounterpartyId -> CounterpartyState -> Maybe Counterparty
findCounterparty i (CounterpartyState m) = Map.lookup i m


findAllCounterparties :: CounterpartyState -> [Counterparty]
findAllCounterparties (CounterpartyState m) = Map.elems m


{- | 名称（前後の空白を除いて完全一致）が同じ有効な取引先。
無効化した取引先は新しい記録に使えないので含めない（MS4）。
-}
findUsableCounterpartiesNamed :: Text -> CounterpartyState -> [Counterparty]
findUsableCounterpartiesNamed raw state =
    [ c
    | c <- findAllCounterparties state
    , isActive c
    , T.strip (counterpartyName (counterpartyContent c)) == T.strip raw
    ]


{- | 同じ相手を二度登録したかもしれない、有効な取引先（CHK-MST-06）。登録番号が同じものと、名称が同じで登録番号が
食い違わないものを、それぞれまとめる。名称が同じでも別の相手のことがあるので、機械ではまとめない。
-}
findLookAlikeCounterparties :: CounterpartyState -> [[CounterpartyId]]
findLookAlikeCounterparties state = map (map counterpartyId) (sameNumber <> sameName)
    where
        usable = filter isActive (findAllCounterparties state)
        numberOf = counterpartyRegistration . counterpartyContent
        nameOf = T.strip . counterpartyName . counterpartyContent
        alike key = filter ((> 1) . length) (Map.elems (Map.fromListWith (flip (<>)) key))
        sameNumber = alike [(number, [c]) | c <- usable, Just number <- [registrationNumberText <$> numberOf c]]
        -- 全員に登録番号があれば、同じ番号の組として挙がるか、別の相手である
        sameName = filter (any (isNothing . numberOf)) (alike [(nameOf c, [c]) | c <- usable])


-- | 新しい記録から参照してよいか（MS4・J13）。取消・訂正が元の参照を引き継ぐときは使わない。
findCounterpartyProblem :: CounterpartyId -> CounterpartyState -> Maybe CounterpartyProblem
findCounterpartyProblem i state = case findCounterparty i state of
    Nothing -> Just UnknownCounterparty
    Just c
        | isActive c -> Nothing
        | otherwise -> Just InactiveCounterparty


-- | 'findCounterpartyProblem' を場面に合わせる。受け取った記録は、停止した取引先を理由に断らない。
findCounterpartyProblemOn
    :: Occasion -> CounterpartyId -> CounterpartyState -> Maybe CounterpartyProblem
findCounterpartyProblemOn occasion i state = case (occasion, findCounterpartyProblem i state) of
    (Receiving, Just InactiveCounterparty) -> Nothing
    (_, problem) -> problem


-- | 入力の自己検証：名称・フリガナは空でなく、区分は重複しない。
validateInput :: CounterpartyInput -> Validation [CounterpartyError] ()
validateInput i =
    check (not (isBlank (counterpartyName i))) BlankCounterpartyName
        *> check (not (any isBlank (counterpartyKana i))) BlankCounterpartyKana
        *> check (not (any isBlank (counterpartyPaymentTerms i))) BlankCounterpartyPaymentTerms
        *> traverse_ (failure . pure . DuplicateCounterpartyRole) (duplicates (toList (counterpartyRoles i)))
    where
        duplicates roles = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(r, 1) | r <- roles]))


-- | コマンドを検証してイベントを返す。
decide :: CounterpartyCommand -> CounterpartyState -> Either [CounterpartyError] [CounterpartyEvent]
decide command state = case command of
    RegisterCounterparty i content ->
        toEither $
            [CounterpartyRegistered i content]
                <$ ( check (isNothing (findCounterparty i state)) (DuplicateCounterpartyId i)
                        *> validateInput content
                   )
    ChangeCounterparty i content r -> withCounterparty i \c ->
        toEither $
            [CounterpartyChanged i content r]
                <$ ( validateInput content
                        *> check (counterpartyContent c /= content) (CounterpartyUnchanged i)
                   )
    DeactivateCounterparty i r -> withCounterparty i \c ->
        if isActive c then Right [CounterpartyDeactivated i r] else Left [CounterpartyAlreadyInactive i]
    ReactivateCounterparty i r -> withCounterparty i \c ->
        if isActive c then Left [CounterpartyAlreadyActive i] else Right [CounterpartyReactivated i r]
    where
        withCounterparty i k = maybe (Left [CounterpartyNotFound i]) k (findCounterparty i state)


-- | そのイベントを生じる操作。届いた記録を判断し直すために使う。
commandOf :: CounterpartyEvent -> CounterpartyCommand
commandOf = \case
    CounterpartyRegistered i content -> RegisterCounterparty i content
    CounterpartyChanged i content r -> ChangeCounterparty i content r
    CounterpartyDeactivated i r -> DeactivateCounterparty i r
    CounterpartyReactivated i r -> ReactivateCounterparty i r


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: CounterpartyState -> CounterpartyEvent -> CounterpartyState
applyEvent (CounterpartyState m) = \case
    CounterpartyRegistered i content -> CounterpartyState (Map.insert i (Counterparty i content Active) m)
    CounterpartyChanged i content _ -> on i \c -> c {counterpartyContent = content}
    CounterpartyDeactivated i r -> on i \c -> c {counterpartyStatus = Inactive r}
    CounterpartyReactivated i _ -> on i \c -> c {counterpartyStatus = Active}
    where
        on i f = CounterpartyState (Map.adjust f i m)
