{- | OWL の判断を eyrie の規則として、並べ方を変えて試す（FR-EYR-118）。

記録は、書いた者が知っている状態で一つずつ作る。二つの組だけでは出ない違いを、枝分かれを重ねた履歴で探す。
-}
module Steps
    ( Written (..)
    , newBook
    , histories
    , refusedAlone
    , firstAllowed
    , commands
    , fresh
    , numbered
    , i'
    , ruleOf
    , bookkeeping
    , withoutWriters
    , withParents
    , bothPass
    , hasConcurrent
    , refusals
    , wroteAny
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (bimap, first)
import Data.Either (rights)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Word (Word64)
import Domain.Authority.Speaker (Speaker (SaidToBe))
import Domain.Book
import Domain.Book.Account
    ( AccountCommand (..)
    , AccountType (..)
    , NewAccount (..)
    , SubaccountRequirement (..)
    , accountId
    , findAllAccounts
    , parent
    , subaccountsOf
    )
import Domain.Book.Step (Judged (..), Refusal (..), nothingJudged)
import Domain.Event (DomainEvent (..))
import Domain.Management.Tags (Axis (..), AxisRequirement (..))
import Domain.Membership (MemberRole (Bookkeeper))
import Domain.Period.FiscalYear (PeriodCommand (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (..))
import Domain.Shared.Reason (Reason, mkReason)
import Eyrie (CommitId, Rule (..), Standpoint (..))
import Eyrie.Testing.Order
import Eyrie.Testing.Scenario (sampleId)
import Infrastructure.Lineage.Application (txOf)
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID
import Domain.Authority qualified as Owl
import Domain.Authority.Carried qualified as Owl
import Domain.Book.Step qualified as Owl


-- | 一つの記録。
data Written = Written {
    parents :: Set CommitId
    , wrote :: [DomainEvent]
    }
    deriving stock (Eq, Show)


-- | 少しの勘定科目と 2027 年度だけがある帳簿。
newBook :: Either String (Judged CommitId)
newBook = do
    created <-
        first show $
            createBook
                (Id (UUID.fromWords64 0x0198000000007000 0x8000000000000000))
                (BookInput "帳簿" (Entity "事業" SoleProprietor) JPY "Asia/Tokyo")
    empty <- put nothingJudged [BookEvent created]
    foldM
        (\judged command -> put judged =<< first show (decide command (judgedBook judged)))
        empty
        ( map WriteAccount accounts
            <> [WritePeriod (AddFiscalYear (fromGregorian 2027 1 1) (fromGregorian 2027 12 31))]
        )
    where
        root n code kind = AddAccount (i' n) (NewAccount code code Nothing (Just kind) False False False False)
        under p n code leaf = AddAccount (i' n) (NewAccount code code (Just (i' p)) Nothing leaf False False False)
        accounts =
            [ root 1 "1" Asset
            , root 2 "5" Expense
            , under 1 3 "11" False
            , under 1 4 "12" False
            , under 3 5 "1101" True
            , under 3 6 "1102" True
            , under 2 7 "5001" True
            ]
        put judged events = first show (Owl.step (bookkeeping (sampleId 0) (const True)) events judged)


-- | 記帳だけをする端末の立場。権限の状態は、別の試験（"ThreatSpec"）で確かめる。
bookkeeping :: CommitId -> (CommitId -> Bool) -> Owl.Standpoint CommitId
bookkeeping name known =
    Owl.Standpoint {
        Owl.self = name
        , Owl.knows = known
        , Owl.speaker = SaidToBe "試験"
        , Owl.writtenAt = UTCTime (fromGregorian 2027 3 1) 0
        , Owl.selfTx = txOf name
        , Owl.backing =
            Owl.Backing
                ( Owl.Basis
                    (Owl.Standing everyone everyone)
                    Map.empty
                    everyone
                    Nothing
                    Map.empty
                    Map.empty
                    Map.empty
                )
                []
        }
    where
        writer = Owl.permissionsOf (Owl.Device (i' 900) Bookkeeper)
        everyone = Map.fromList [(Owl.Enrolled name 0, writer), (Owl.Enrolled name 1, Owl.permissionsOf Owl.Waiver)]


ruleOf :: Judged CommitId -> Rule () Written (Judged CommitId) Refusal
ruleOf start' = Rule start' \at written -> Owl.step (bookkeeping (self at) (knows at)) (wrote written)


-- | 書き換えの控えを持たない規則。並べ替えの試験が、控えのない誤りを見つけることを確かめるために使う。
withoutWriters :: Judged CommitId -> Rule () Written BookState [BookError]
withoutWriters base = Rule (judgedBook base) \_ written state ->
    either
        (\case NotAllowed errors -> Left errors; _ -> Right state)
        (Right . judgedBook)
        ( Owl.step
            (bookkeeping (sampleId 0) (const True))
            (wrote written)
            base {judgedBook = state}
        )


{- | 根から枝分かれして広がる履歴。書く者は、親から見える状態で OWL が許す操作だけを書く。
親どうしが競合しているときは、一つの親だけを継ぐ。
-}
histories
    :: (CommitId -> BookState -> Gen [BookCommand]) -> Judged CommitId -> Gen (Map CommitId Written)
histories commandsOf base = do
    count <- chooseInt (3, 8)
    foldM grow Map.empty (map sampleId [1 .. count])
    where
        grow made name = do
            known <- Set.fromList . take 2 <$> shuffle (Map.keys made)
            alone <- arbitrary
            let
                above = if alone then Set.empty else known
            (parents', state) <- case stateAbove made above of
                Just state -> pure (above, state)
                Nothing -> pure (Set.take 1 above, fromMaybe base (stateAbove made (Set.take 1 above)))
            written <- firstAllowed (judgedBook state) (commandsOf name (judgedBook state))
            pure (maybe made (\events -> Map.insert name (Written parents' events) made) written)
        stateAbove made above = case refusals base (Map.restrictKeys made (ancestry made above)) of
            (state, []) -> Just state
            _ -> Nothing


{- | 一台で順に書いた記録と、当て終えた状態。断られたら、その記録と理由。

書いた者がすべてを知っているので、OWL が許した操作を断ってはならない。
-}
refusedAlone
    :: (CommitId -> BookState -> Gen [BookCommand])
    -> Judged CommitId
    -> Gen (Either ([DomainEvent], Refusal) (Judged CommitId, [DomainEvent]))
refusedAlone commandsOf base = do
    count <- chooseInt (3, 8)
    foldM grow (Right (base, [])) (map sampleId [1 .. count])
    where
        grow (Left refused) _ = pure (Left refused)
        grow (Right (judged, before')) name =
            maybe (Right (judged, before')) (apply judged before' name)
                <$> firstAllowed (judgedBook judged) (commandsOf name (judgedBook judged))
        apply judged before' name events =
            bimap
                (events,)
                (,before' <> events)
                (Owl.step (bookkeeping name (const True)) events judged)


-- | 状態が許す最初の操作のイベント。
firstAllowed :: BookState -> Gen [BookCommand] -> Gen (Maybe [DomainEvent])
firstAllowed state gen = listToMaybe . filter (not . null) . rights . map (decideAll state) <$> vectorOf 20 gen
    where
        decideAll from = fmap snd . foldM next (from, [])
        next (reached, events) command = do
            more <- decide command reached
            pure (foldl' applyEvent reached more, events <> more)


-- | 番号の順に当てた状態と、断られた記録。
refusals :: Judged CommitId -> Map CommitId Written -> (Judged CommitId, [CommitId])
refusals base made = foldl' put (base, []) (Map.toAscList made)
    where
        put (state, refused) (name, w) =
            either
                (const (state, name : refused))
                (,refused)
                (Owl.step (bookkeeping name (`Set.member` ancestry made (parents w))) (wrote w) state)


ancestry :: Map CommitId Written -> Set CommitId -> Set CommitId
ancestry made names = names <> foldMap (foldMap (ancestry made . parents) . (`Map.lookup` made)) names


-- | 同じ対象・同じ値に当たりやすいよう、選択肢を少なくする。
commands :: CommitId -> BookState -> Gen BookCommand
commands name state =
    oneof
        [ ChangeBookSetting <$> elements [RenameBook "甲", RenameBook "乙", ChangeTimeZone "UTC"] <*> why
        , fmap WriteAccount $ RenameAccount <$> account <*> code <*> elements ["甲", "乙"] <*> why
        , fmap WriteAccount $ MoveAccount <$> account <*> account <*> why
        , fmap WriteAccount $ DeactivateAccount <$> account <*> why
        , fmap WriteAccount $ ReactivateAccount <$> account <*> why
        , fmap WriteAccount $ AddAccount (fresh name) <$> newAccount
        , fmap WriteAccount $ (\a -> AddSubaccount a (fresh name)) <$> account <*> code <*> pure "内訳"
        , fmap WriteAccount $ (\(a, s) c -> ChangeSubaccount a s c "内訳") <$> subaccount <*> code <*> why
        , fmap WriteAccount $ uncurry DeactivateSubaccount <$> subaccount <*> why
        , fmap WriteAccount $ SetSubaccountRequirement <$> account <*> elements [Optional, Required] <*> why
        , fmap WriteAccount $
            (\a -> SetAxisRequirement a DepartmentAxis)
                <$> account
                <*> elements [AxisOptional, AxisRequired]
                <*> why
        , WritePeriod <$> elements [AddFiscalYear s e | (s, e) <- years]
        ]
    where
        all' = findAllAccounts (bookChart state)
        made = filter (isMade . accountId) all'
        -- 半分は同じ科目に当て、同じ値を重ねて書く履歴を増やす
        account = accountId <$> oneof [elements (take 1 usual), elements usual]
        usual = made <> filter (isJust . parent) all'
        newAccount =
            (\p c folder -> NewAccount c "追加" (Just p) Nothing (not folder) False False False)
                <$> account
                <*> code
                <*> arbitrary
        subaccount = case [(accountId a, s) | a <- all', s <- Map.keys (subaccountsOf a)] of
            [] -> (,fresh name) <$> account
            some -> elements some
        code = elements ["9001", "9002", "9003"] :: Gen Text
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"]) :: Gen Reason


years :: [(Day, Day)]
years =
    [ (fromGregorian 2028 1 1, fromGregorian 2028 12 31)
    , (fromGregorian 2028 1 1, fromGregorian 2028 6 30)
    , (fromGregorian 2026 1 1, fromGregorian 2026 12 31)
    , (fromGregorian 2029 1 1, fromGregorian 2029 12 31)
    ]


-- | 記録ごとに違う識別子。
fresh :: CommitId -> Id k
fresh = numbered 0


-- | 一つの記録が使う、いくつかの識別子。
numbered :: Word64 -> CommitId -> Id k
numbered k name = Id (UUID.fromWords64 madeHere (0x8000000000000000 + 16 * number + k))
    where
        number = sum [n | n <- [1 .. 8], sampleId (fromIntegral n) == name]


-- | 'newBook' が使う識別子。
i' :: Word64 -> Id k
i' n = Id (UUID.fromWords64 0x0198000000007000 (0x8000000000000000 + n))


isMade :: Id k -> Bool
isMade (Id u) = fst (UUID.toWords64 u) == madeHere


madeHere :: Word64
madeHere = 0x0199000000007000


-- | 両方の順で通ったか。
bothPass :: Swapped state violation -> Bool
bothPass d = case (inOrder d, reversed d) of
    (Right _, Right _) -> True
    _ -> False


withParents :: Map CommitId Written -> Map CommitId (Set CommitId, Written)
withParents = Map.map (\w -> (parents w, w))


-- | 互いに知らない記録の組があるか。
hasConcurrent :: Map CommitId Written -> Bool
hasConcurrent made =
    or
        [ a < b && Set.notMember a (above b) && Set.notMember b (above a)
        | a <- toList (Map.keysSet made)
        , b <- toList (Map.keysSet made)
        ]
    where
        above n = foldMap (ancestry made . parents) (Map.lookup n made)


wroteAny :: (DomainEvent -> Bool) -> Map CommitId Written -> Bool
wroteAny p = any (any p . wrote) . toList
