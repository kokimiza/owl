-- | 利用側が渡すもの（設計書 7.1）。
module Eyrie.Application
    ( Application (..)
    , FastCodec (..)
    , Entry (..)
    , ValueRef (..)
    , valueRefDocument
    , readValueRef
    , Draft (..)
    , Custody (..)
    , KeyFailure (..)
    , Signer (..)
    )
where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

import Eyrie.Commit
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Format.Body
import Eyrie.Format.Envelope
import Eyrie.Format.Fields
import Eyrie.Format.Signature
import Eyrie.Judge


-- | 純粋な関数だけからなる。どの入力にも値を返すこと（FR-EYR-065）。
data Application permission event state violation = Application {
    ruling :: Rules permission (Entry event) state violation
    , decodeEvent :: Typed ValueRef -> Maybe event
    {- ^ 知らない型・版なら、ない。抹消できる値は、中身ではなく参照で渡す。中身に頼る状態を作れないので、
    抹消の前と後、抹消した端末とまだの端末で、状態が食い違わない（EI-3）
    -}
    , controlOf :: event -> Maybe (Control permission)
    , reliesOn :: Entry event -> Map Principal (Set permission)
    , erases :: event -> Set ValueRef
    -- ^ 抹消の宣言。よいかどうかは規則が決める。採用されたものだけが効く
    , checkSignature :: event -> SignedMessage -> Signature -> Checked
    -- ^ 登録したイベントが持つ公開鍵で、著者と連名の署名を確かめる
    , digests :: Digests
    , copying :: Maybe (FastCodec permission event)
    -- ^ なければ、写しを作らない。開くたびに、すべてを復号して確かめる
    }


{- | 写しに使う、速く読める形（設計書 6.2）。写しは、確かめ終えた結果を持つ。だから 'codecVersion' は、この並べ方だけでなく、
'decodeEvent'・'controlOf'・'reliesOn'・'erases'・'checkSignature' のどれかの答えを変えたときにも変える。変え忘れると、古い
答えのまま開く。規則（'ruling'）は、開くたびに計算し直すので、含まない。

'unpackEvent' と 'unpackPermission' は、渡されたバイト列をつかまず、計算し終えた値を返すこと。
-}
data FastCodec permission event = FastCodec {
    codecVersion :: Text
    , packEvent :: event -> Builder
    , unpackEvent :: ByteString -> Maybe event
    , packPermission :: permission -> Builder
    , unpackPermission :: ByteString -> Maybe permission
    }


-- | 規則に渡す、一つのコミットの中身。
data Entry event = Entry {
    spokenBy :: Principal
    , spoken :: [event]
    -- ^ 解決のコミットでは空
    , about :: Document ValueRef
    -- ^ 付随情報
    , because :: Document ValueRef
    -- ^ 競合を解いた理由。解決のほかは 'Null'
    }
    deriving stock (Eq, Show)


-- | 抹消できる値の所在。コミットと、その中の番号（設計書 2.6）。
data ValueRef = ValueRef {
    valueIn :: !CommitId
    , valueNumber :: !Int
    }
    deriving stock (Eq, Ord, Show)


-- | 抹消を宣言するイベントが、値を指すための書き方。
valueRefDocument :: ValueRef -> Document r
valueRefDocument (ValueRef commit number) =
    object
        [ ("alg", Written method)
        , ("number", Small (Int53 (fromIntegral number)))
        , ("value", Written (toHex (commitIdBytes commit)))
        ]
    where
        DigestName method = digestName commit


readValueRef :: Document r -> Maybe ValueRef
readValueRef =
    either (const Nothing) Just . record do
        method <- field "alg" (fmap DigestName . aText)
        ValueRef <$> field "value" (bytesOf (commitId method)) <*> field "number" aCount


-- | 書こうとするもの。抹消できる値は、中身を持つ。
data Draft = Draft {
    said :: NonEmpty (Typed Plain)
    , aside :: Document Plain
    , besides :: Map Enrollee Signer
    -- ^ 著者のほかに署名する主体（FR-EYR-142、143）。同じコミットのダイジェストに署名する
    }


-- | 鍵の置き場。入出力を伴う。置き場を読めないことと、鍵を持っていないことを区別する。
data Custody = Custody {
    findKey :: KeyName -> IO (Either KeyFailure (Maybe RecordKey))
    , findDeviceKey :: IO (Either KeyFailure (Maybe DeviceKey))
    -- ^ 写しを守る鍵。この端末から出さず、記録の鍵とは別に作る。なければ、写しを使わずに開く
    }


data KeyFailure
    = KeysUnreachable
    | -- | 本人が断った
      Declined
    deriving stock (Eq, Show)


data Signer = Signer {
    scheme :: Text
    , sign :: SignedMessage -> IO (Either KeyFailure ByteString)
    }
