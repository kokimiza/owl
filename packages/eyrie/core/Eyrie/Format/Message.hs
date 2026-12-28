{- | 端末の間で渡す、二つの伝文（設計書 5.2）。運び手には、中身の分からないバイト列である。

どちらも、記録の鍵を持たない端末でも開ける。付帯物（鍵の封筒など）を先に受け取らないと、鍵が手に入らないためである。
コミットと証言と要約は、それぞれ記録の鍵で封がしてある。
-}
module Eyrie.Format.Message
    ( Greeting (..)
    , renderGreeting
    , readGreeting
    , Parcel (..)
    , renderParcel
    , readParcel
    , ParcelLimit (..)
    , limitBytes
    , mkParcelLimit
    , smallestLimit
    , frameSize
    , itemOverhead
    , Attachment (..)
    , renderAttachment
    , readAttachment
    , nameOfAttachment
    , Summary (..)
    , sealSummary
    , openSummary
    )
where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.Set (Set)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Eyrie.Commit (CommitId, Principal)
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Document.Canonical
import Eyrie.Failure
import Eyrie.Format.Commit (largest)
import Eyrie.Format.Envelope
import Eyrie.Format.Fields
import Eyrie.Format.Pack
import Eyrie.Name


-- | 挨拶。持っている付帯物の名前と、封をした要約。要約は、使える鍵がなければ付けられない。
data Greeting = Greeting {
    attachmentsHere :: Set Name
    , sealedSummary :: Maybe ByteString
    }
    deriving stock (Eq, Show)


renderGreeting :: Greeting -> ByteString
renderGreeting greeting =
    framed
        "eyriegrt"
        (foldMap nameBytes (attachmentsHere greeting) : foldMap pure (sealedSummary greeting))


readGreeting :: ByteString -> Either Unreadable Greeting
readGreeting bytes =
    unframed "eyriegrt" bytes >>= \case
        [names] -> (`Greeting` Nothing) <$> namesIn names
        [names, summary] -> (`Greeting` Just summary) <$> namesIn names
        _ -> misshapen
    where
        namesIn = fmap Set.fromList . maybe misshapen Right . traverse mkName . pieces
        pieces rest
            | BS.null rest = []
            | otherwise = BS.take 16 rest : pieces (BS.drop 16 rest)


-- | 届けるもの。どれも、置く前に受け取った側が確かめる。
data Parcel = Parcel {
    attachments :: [Attachment]
    , witnesses :: [ByteString]
    , commits :: [ByteString]
    }
    deriving stock (Eq, Show)


renderParcel :: Parcel -> ByteString
renderParcel parcel =
    framed
        "eyriesnd"
        ( map (BS.cons 1 . renderAttachment) (attachments parcel)
            <> map (BS.cons 2) (witnesses parcel)
            <> map (BS.cons 3) (commits parcel)
        )


readParcel :: ByteString -> Either Unreadable Parcel
readParcel bytes = unframed "eyriesnd" bytes >>= fmap (foldr joined (Parcel [] [] [])) . traverse item
    where
        joined (Parcel a b c) (Parcel a' b' c') = Parcel (a <> a') (b <> b') (c <> c')
        item one = case BS.uncons one of
            Just (1, rest) -> (\a -> Parcel [a] [] []) <$> readAttachment rest
            Just (2, rest) -> Right (Parcel [] [rest] [])
            Just (3, rest) -> Right (Parcel [] [] [rest])
            _ -> misshapen


{- | 一つの伝文の大きさの上限。運び手が、さらに包む分は含まない。

最大のコミットが一つも入らない上限では、そのコミットを渡せず、同期がそこで止まる。だから 'mkParcelLimit' で作れない。
-}
newtype ParcelLimit = ParcelLimit Int
    deriving stock (Eq, Ord, Show)


-- | 欄にすると、公開した先で書き換えられる。
limitBytes :: ParcelLimit -> Int
limitBytes (ParcelLimit n) = n


mkParcelLimit :: Int -> Maybe ParcelLimit
mkParcelLimit n = ParcelLimit n <$ guard (ParcelLimit n >= smallestLimit)


smallestLimit :: ParcelLimit
smallestLimit = ParcelLimit (frameSize + itemOverhead + largest)


-- | 伝文の初めの、印と版と数の大きさ。
frameSize :: Int
frameSize = 13


-- | 一件ごとの、長さと種類の大きさ。
itemOverhead :: Int
itemOverhead = 5


-- | 途中で切れていれば、読めた所までも使わない。もう一度受け取れる。
unframed :: ByteString -> ByteString -> Either Unreadable [ByteString]
unframed magic bytes = case readFramed magic bytes of
    (items, Nothing) -> Right items
    (_, Just reason) -> Left reason


-- | 付帯物。中身は解釈せず、採否にも使わない（FR-EYR-125）。
data Attachment = Attachment {
    kind :: Text
    , payload :: ByteString
    }
    deriving stock (Eq, Ord, Show)


renderAttachment :: Attachment -> ByteString
renderAttachment one = framed "eyrieatt" [TE.encodeUtf8 (kind one), payload one]


readAttachment :: ByteString -> Either Unreadable Attachment
readAttachment bytes =
    unframed "eyrieatt" bytes >>= \case
        [named, content] | Right text <- Utf8.decodeUtf8' named, not (T.null text) -> Right (Attachment text content)
        _ -> misshapen


-- | 種類と中身から決まる。同じものは同じ名前になり、壊れていれば名前と合わない。
nameOfAttachment :: Attachment -> Maybe Name
nameOfAttachment one = mkName (BS.take 16 (hashFor "eyrie/attachment/1" [renderAttachment one]))


-- | 位置の要約。
data Summary = Summary {
    held :: Set CommitId
    , full :: Set Principal
    -- ^ 除外されたコミットが上限に達していて、もう受け取らない著者（FR-EYR-123）
    }
    deriving stock (Eq, Show)


sealSummary :: RecordKey -> RecordName -> Name -> Nonce -> Summary -> Maybe ByteString
sealSummary key inRecord name nonce summary = sealEnvelope ForSummary key inRecord name nonce (renderPlain written)
    where
        written =
            object
                [ ("commits", List (commitIdDocument <$> Set.toAscList (held summary)))
                , ("full", List (principalDocument <$> Set.toAscList (full summary)))
                ]


openSummary :: Methods -> RecordKey -> RecordName -> ByteString -> Either Unreadable Summary
openSummary methods key inRecord envelope = do
    (_, content) <- openEnvelope ForSummary key inRecord envelope
    readPlain content
        >>= record
            ( Summary
                <$> (Set.fromList <$> field "commits" (aList (aCommitId methods)))
                <*> (Set.fromList <$> field "full" (aList (aPrincipal methods)))
            )
