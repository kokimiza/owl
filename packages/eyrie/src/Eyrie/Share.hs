{- | 端末の間のやり取り（設計書 5.1、5.2）。

一往復で済む。双方が挨拶を送り、届いた挨拶に、相手にないものを返す。運び手は、不透明なバイト列を運ぶだけである。
-}
module Eyrie.Share
    ( greet
    , greetUnregistered
    , Greeted (..)
    , Asking (..)
    , respond
    , serves
    , receiveParcel
    , receiveParcelUnregistered
    , Received (..)
    , ShareFailure (..)
    )
where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List (partition)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Attach
import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Failure
import Eyrie.Format.Envelope
import Eyrie.Format.Message
import Eyrie.Import
import Eyrie.Judge (isServed)
import Eyrie.Name
import Eyrie.Offer
import Eyrie.Record
import Eyrie.Shed
import Eyrie.Store
import Eyrie.Testify


data ShareFailure
    = ShareUnread StoreFailure
    | ShareLocked KeyFailure
    | -- | 相手の伝文が読めない
      NotUnderstandable Unreadable
    | -- | 登録されていない主体。利用側の取り違えか、登録がまだ届いていない
      NotOneOfUs
    | -- | 失効しているか、登録が採用されていないので、渡さない相手。接続を切る
      NotServed
    | NotOffered OfferFailure
    | WitnessesFailed WitnessFailure
    | NotTaken ImportFailure
    deriving stock (Eq, Show)


-- | 送る挨拶と、それで何が届くか。
data Greeted = Greeted {
    toSend :: ByteString
    , asking :: Asking
    }
    deriving stock (Eq, Show)


data Asking
    = ForCommits
    | -- | 封をする鍵がない。付帯物だけが届く。鍵の封筒が届いたら、もう一度挨拶する。届かなければ、遅れたままになる
      ForAttachmentsOnly
    deriving stock (Eq, Show)


{- | 登録がまだ自分の写しに届いていない端末の挨拶。付帯物の名前だけを知らせる。要約は封ができないので付けない。
相手は、登録を知らない相手として、登録を含む記録から渡す（設計書 11.5）。
-}
greetUnregistered :: Record s permission event state violation -> IO (Either ShareFailure Greeted)
greetUnregistered r = runExceptT do
    names <- Map.keysSet . attachedOnes <$> withExceptT ShareUnread (ExceptT (attachedTo (store r)))
    pure (Greeted (renderGreeting (Greeting names Nothing)) ForAttachmentsOnly)


-- | 自分の持つものを知らせる。封ができる鍵がなければ、付帯物の名前だけを知らせる。
greet
    :: Ord permission
    => Record s permission event state violation -> Principal -> IO (Either ShareFailure Greeted)
greet r me = runExceptT do
    unless (Map.member me (enrolled r)) (throwE NotOneOfUs)
    ring <- lift (ringOf r)
    names <- Map.keysSet . attachedOnes <$> withExceptT ShareUnread (ExceptT (attachedTo (store r)))
    key <- withExceptT ShareLocked (sharedKey r ring me)
    name <- lift (fresh 16 mkName)
    nonce <- lift (fresh 24 mkNonce)
    let
        summarized = key >>= \k -> sealSummary k (label r) name nonce (Summary (summary r) (closedTo r))
    pure
        ( Greeted
            (renderGreeting (Greeting names summarized))
            (maybe ForAttachmentsOnly (const ForCommits) summarized)
        )


{- | 相手の挨拶に、相手にないものを、運び手の上限までの伝文に分けて、順に渡す。それより大きなものは、一つだけを入れる。証言と付帯物を先に渡す。

相手の要約を読む鍵がなければ、付帯物だけを渡す。相手から新しい鍵の封筒を受け取った後の、次のやり取りで続ける。ただし、相手が自分の
登録をまだ知らないはずなら、相手の最後の証言より後のコミットも渡す。登録を知られるまで、相手は何も渡してくれないためである。

相手の主体は、接続で確かめたものを渡す。挨拶には書かれていない。失効した相手などには、付帯物も渡さない。
-}
respond
    :: Ord permission
    => Record s permission event state violation
    -> Principal
    -> Principal
    -> ParcelLimit
    -> ByteString
    -> (ByteString -> IO ())
    -> IO (Either ShareFailure (Done ()))
respond r me peer limit greeting send = runExceptT do
    unless (Map.member peer (enrolled r)) (throwE NotOneOfUs)
    unless (serves r peer) (throwE NotServed)
    hello <- except (first NotUnderstandable (readGreeting greeting))
    ring <- lift (ringOf r)
    here <- attachedOnes <$> withExceptT ShareUnread (ExceptT (attachedTo (store r)))
    theirs <- traverse (opening ring) (sealedSummary hello)
    said <- withExceptT WitnessesFailed (ExceptT (heardSoFar r))
    let
        toAttach = Map.elems (Map.withoutKeys here (attachmentsHere hello))
    traverse_ (\as -> giving (Parcel as [] [])) (batches most (BS.length . renderAttachment) toAttach)
    case theirs of
        Just (Just known) -> do
            traverse_ (\ws -> giving (Parcel [] ws [])) (batches most BS.length said)
            served <$> commitsOf (filter (`Set.notMember` unwantedBy r (full known)) (lackedBy r (held known)))
        _ -> do
            testimony <- withExceptT WitnessesFailed (testifiedBy r ring peer)
            let
                unseen = lackedBy r (Set.insert (rootOf r) testimony)
            -- 相手が鍵を替えた後に登録された端末は、要約を読めず、登録を知られていないので、鍵ももらえない。
            -- 参加したばかりで自分の登録が写しにない端末も同じで、登録を含む記録が届くまで進めない
            served
                <$> if enrolledIn me `elem` unseen || enrolledIn peer `elem` unseen
                    then commitsOf unseen
                    else pure []
    where
        served kept' = Done () [ErasureWithheld kept' | not (null kept')]
        most = limitBytes limit - frameSize
        giving = lift . send . renderParcel
        commitsOf = \case
            [] -> pure []
            ids -> do
                batch <- withExceptT NotOffered (ExceptT (envelopesFor r most ids))
                unless (null (carried batch)) (giving (Parcel [] [] (carried batch)))
                (withheld batch <>) <$> commitsOf (remaining batch)
        opening ring sealed' = case readHeader sealed' of
            Left (Newer _) -> pure Nothing
            Left reason -> throwE (NotUnderstandable reason)
            Right header ->
                withExceptT ShareLocked (ExceptT (unlocking ring (label r) (headerKey header))) >>= \case
                    Nothing -> pure Nothing
                    Just key ->
                        either
                            (throwE . NotUnderstandable)
                            (pure . Just)
                            (openSummary (computable ring) key (label r) sealed')


-- | いま、この主体に記録を渡すか。取り込むたびに尋ね、渡さなくなった相手との接続を切る。
serves :: Ord permission => Record s permission event state violation -> Principal -> Bool
serves r = isServed (calculated r)


batches :: Int -> (a -> Int) -> [a] -> [[a]]
batches most sizeOf = go [] 0
    where
        go run total = \case
            [] -> [reverse run | not (null run)]
            one : rest
                | null run || total + size <= most -> go (one : run) (total + size) rest
                | otherwise -> reverse run : go [one] size rest
                where
                    size = sizeOf one + itemOverhead


data Received s permission event state violation = Received {
    imported :: Imported s permission event state violation
    , findings :: [Finding]
    , unwelcome :: Int
    -- ^ 利用側が受け取らなかった付帯物の数
    }


{- | 届いた伝文を一つ受け取る。付帯物は、利用側が確かめたものだけを置く。鍵の封筒が届いて開けるようになった保留も、続けて
取り込む。
-}
receiveParcel
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> Principal
    -> (Attachment -> Bool)
    -> ByteString
    -> IO (Either ShareFailure (Done (Received s permission event state violation)))
receiveParcel r me = receiveParcelAs r (Just me)


-- | 登録がまだ自分の写しに届いていない端末が伝文を受け取る。自分の証言との照合はしない。
receiveParcelUnregistered
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> (Attachment -> Bool)
    -> ByteString
    -> IO (Either ShareFailure (Done (Received s permission event state violation)))
receiveParcelUnregistered r = receiveParcelAs r Nothing


receiveParcelAs
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> Maybe Principal
    -> (Attachment -> Bool)
    -> ByteString
    -> IO (Either ShareFailure (Done (Received s permission event state violation)))
receiveParcelAs r me welcome bytes = runExceptT do
    parcel <- except (first NotUnderstandable (readParcel bytes))
    let
        (good, bad) = partition welcome (attachments parcel)
    withExceptT ShareUnread (ExceptT (attach (store r) good))
    Done got warned <- withExceptT NotTaken (ExceptT (importCommits r (commits parcel)))
    noticed <-
        withExceptT
            WitnessesFailed
            (ExceptT (hear (recordNow got) me (everKept r) (witnesses parcel)))
    pure (Done (Received got noticed (length bad)) warned)
