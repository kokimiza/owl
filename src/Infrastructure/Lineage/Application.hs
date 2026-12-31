{- | OWL の帳簿を、eyrie の記録として扱うための組み合わせ（packages/eyrie/docs/design/08-owl.md 8.11）。

判断は、権限を "Domain.Authority"、記録の中身を "Domain.Book.Step" が行う。ここでは、eyrie が確かめた事実を、その二つが読む形に
直すだけとする。
-}
module Infrastructure.Lineage.Application
    ( bookApplication
    , BookApplication
    , Objection (..)
    , standpointOf
    , txOf
    )
where

import Data.Bifunctor (first)
import Data.Bits ((.&.), (.|.))
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Word (Word8)
import Eyrie hiding (Judged, Refusal, Rule (..), Standpoint (..))

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID
import Eyrie qualified
import Eyrie.Definition qualified as Definition

import Domain.Actor.Registry (OrganizationId)
import Domain.Authority (Standing (..))
import Domain.Authority.Carried (Basis (..), Carried)
import Domain.Authority.Key (mkRecordKeyName)
import Domain.Book.RedactionScope (declaredValues)
import Domain.Book.Settings (BookEvent (BookCreated), BookId, bookId)
import Domain.Book.State (bookRedactions)
import Domain.Book.Step
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (OrganizationCreated))
import Domain.Redaction (RedactionEvent (ValuesRedacted), isValueRedacted)
import Domain.Shared.Digest (digestHex)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Codec.Compact
import Infrastructure.Codec.Redactable (Slot (..), slotsOf)
import Infrastructure.Codec.Remark
import Infrastructure.Codec.Stored (toStored)
import Infrastructure.Lineage.Ruling
import Infrastructure.Lineage.Signing
import Infrastructure.Lineage.Spoken


-- | 記録を断った理由。
data Objection
    = -- | 付随情報を読めない
      RemarkUnreadable String
    | -- | 操作、イベント、抹消の宣言の順に並んでいない
      OutOfOrder
    | -- | 抹消の宣言と、消す値が合わない
      ErasesOtherValues
    | -- | ほかの帳簿か、ほかの組織の記録
      FromElsewhere
    | Refused Refusal
    deriving stock (Eq, Show)


type BookApplication = Application Grant Spoken (Judged CommitId) Objection


{- | 組織と、二度使われた復旧の鍵のうち利用者が選んだ使用から作る。

組織は、パスキーの応答がこの帳簿あてだったかを確かめるのに要る。ほかの帳簿や組織の記録は、署名が正しくても断る（INV-016）。
-}
bookApplication :: BookId -> OrganizationId -> Map Principal CommitId -> BookApplication
bookApplication book org chosen' =
    Definition.withCodec fastSpoken $
        Definition.application
            ( Rules {
                powers = endorsedBy permitted (ruledBy permitted)
                , chosen = chosen'
                , rule = Eyrie.Predictable nothingJudged judged predicted
                }
            )
            Definition.Definition {
                Definition.decodeEvent = either (const Nothing) Just . fromSpoken
                , Definition.controlOf = controlIn
                , Definition.reliesOn = relied
                , Definition.erases = erasedBy
                , Definition.checkSignature = \case
                    Carrying carried -> checkedAgainst org carried
                    -- 登録していない主体の署名は、確かめようがない
                    _ -> \_ _ -> Forged
                }
    where
        judged at entry state = do
            (slots, view, events) <- inputs at entry state
            first Refused (stepWithRedactableSlots slots view events state)
        predicted at entry state = do
            (slots, view, events) <- either (const Nothing) Just (inputs at entry state)
            predictPosting slots view events state
        inputs at entry state = do
            remark <- first RemarkUnreadable (fromRemark (about entry))
            Parts carried events erased <- arranged (spoken entry)
            traverse_ within events
            checkErased (Eyrie.knows at) state events erased
            pure
                ( [(slotNumber slot, slotEvent slot, slotField slot) | slot <- slotsOf (map toStored events)]
                , standpointOf at (spokenBy entry) remark carried
                , events
                )
        within = \case
            MembershipEvent (OrganizationCreated i _ _ _ _) | i /= org -> Left FromElsewhere
            BookEvent (BookCreated created) | bookId created /= book -> Left FromElsewhere
            _ -> Right ()


{- | 使った権限。著者は、権限を使わなくても必ず入れる。

付随情報を読めなければ、著者だけに頼るものとして渡す。記録そのものは、規則が断る。
-}
relied :: Entry Spoken -> Map Principal (Set Grant)
relied entry = Map.insertWith Set.union (spokenBy entry) Set.empty declared
    where
        declared =
            either
                (const Map.empty)
                (fmap (Set.mapMonotonic May) . byPrincipal . using)
                (fromRemark (about entry))
        byPrincipal = Map.mapKeys principalOf


data Parts = Parts [Carried Who] [DomainEvent] (Set ValueRef)


arranged :: [Spoken] -> Either Objection Parts
arranged said'
    | all isErasing erasing && length erasing <= 1 =
        Right (Parts [c | Carrying c <- carrying] [e | Stated e <- stating] (foldMap erasedBy erasing))
    | otherwise = Left OutOfOrder
    where
        (carrying, more) = span isCarrying said'
        (stating, erasing) = span isStated more
        isCarrying = \case Carrying _ -> True; _ -> False
        isStated = \case Stated _ -> True; _ -> False
        isErasing = \case Erasing _ -> True; _ -> False


{- | 実際に消す値は、前の記録で宣言済みのものだけか（設計書 8.4）。

宣言と実体の削除は別の記録にする。全端末が宣言を受け取るまで待つためで、同じ記録で消すと、
まだ宣言を受け取っていない端末の値まで戻らなくなる。
-}
checkErased
    :: (CommitId -> Bool) -> Judged CommitId -> [DomainEvent] -> Set ValueRef -> Either Objection ()
checkErased knew state events erased
    | declares && not (Set.null erased) = Left ErasesOtherValues
    | all declared erased = Right ()
    | otherwise = Left ErasesOtherValues
    where
        declares = or [True | RedactionEvent (ValuesRedacted {}) <- events]
        -- 並行した宣言や短縮した Tx ID の一致だけでは実体を消さない。
        knownDeclarations = declaredValues [es | ((_, c), es) <- Map.toList (judgedOrder state), knew c]
        declared (ValueRef i n) =
            Map.lookup (txOf i) (judgedTransactions state) == Just i
                && Set.member n (Map.findWithDefault Set.empty (txOf i) knownDeclarations)
                && isValueRedacted (txOf i) n (bookRedactions (judgedBook state))


-- | 書いた者の立場。どれも、eyrie が祖先だけから決めたもの。
standpointOf
    :: Eyrie.Standpoint Grant -> Principal -> Remark -> [Carried Who] -> Standpoint CommitId
standpointOf at who remark carried =
    Standpoint {
        self = Eyrie.self at
        , knows = Eyrie.knows at
        , speaker = saidAs remark
        , writtenAt = saidAt remark
        , selfTx = txOf (Eyrie.self at)
        , backing =
            Backing
                Basis {
                    standing = Standing (known (active now)) (known (enrolled now))
                    , lingering = known (permitted <$> lingeringPrincipals state)
                    , used = using remark
                    , writer = if isFirst then Nothing else Just (whoIs who)
                    , verifiers = known (Map.mapMaybe (keyIn . grants) (everyEnrolment state))
                    , holders =
                        Map.fromList
                            [ (name, Set.map whoIs among)
                            | (key, among) <- Map.toList (keyHolders state)
                            , Just name <- [mkRecordKeyName (keyNameBytes key)]
                            ]
                    , issuers = whoIs <$> known (introducers state)
                    }
                carried
        }
    where
        state = Eyrie.authority at
        now = standingFrom permitted state
        isFirst = Map.null (everyEnrolment state)
        known :: Map Principal a -> Map Who a
        known = Map.mapKeysMonotonic whoIs


{- | 帳簿の中で記録を指す識別子。記録のハッシュの先頭から作る（UUID の版 8）。

短くするので、違う記録が同じ識別子になる恐れが、わずかにある。引き直して候補が二つあれば、呼び出し側が断る。
-}
txOf :: CommitId -> Id 'KTx
txOf i = Id (fromMaybe UUID.nil (UUID.fromByteString (LBS.fromStrict (BS.pack marked))))
    where
        marked = zipWith mark [0 ..] (BS.unpack (BS.take 16 (commitIdBytes i)))
        mark :: Int -> Word8 -> Word8
        mark 6 byte = byte .&. 0x0F .|. 0x80
        mark 8 byte = byte .&. 0x3F .|. 0x80
        mark _ byte = byte


-- | 'relied'・'checkedAgainst'・'fromSpoken' の答えを変えたら、先頭の番号も変える。
fastSpoken :: FastCodec Grant Spoken
fastSpoken =
    FastCodec {
        codecVersion = "owl/1/" <> digestHex (compactFingerprint @(Spoken, Grant))
        , packEvent = Builder.byteString . encodeCompact
        , unpackEvent = decodeCompact
        , packPermission = Builder.byteString . encodeCompact
        , unpackPermission = decodeCompact
        }
