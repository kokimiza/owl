-- | 受け入れの判断のテストで使う、帳簿の作成と、そこから分かれる三つの Tx。
module Support.Admission where

import Data.Foldable (toList)
import Data.Text (Text)
import Data.Word (Word64)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env (Committed (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Actor.RecordedEvents (ActorRefusal (..))
import Domain.Book hiding (createBook)
import Domain.Book.Admission
import Domain.Book.AuthoredTx (AuthoredTx (..))
import Domain.Event (DomainEvent (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Digest (TxDigest, sha256Text)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id, Kind (KTx))
import Support.AppFixtures (createRequest, dummyPeer, purchaseContent)
import Support.History


type Entry = (TxHeader, [DomainEvent])


digestOf :: Id 'KTx -> TxDigest
digestOf = sha256Text . T.show


received :: Entry -> ReceivedTx
received (header, events) =
    ReceivedTx {
        receivedAuthored = AuthoredTx header (Set.fromList parents) dummyPeer (Epoch 1) events
        , receivedDigest = digestOf (txId header)
        , receivedParents = Map.fromList [(p, digestOf p) | p <- parents]
        , receivedErased = Set.empty
        }
    where
        parents = txParents (txLink header)


-- | 本人確認はすべて通るものとして判断する。
admitted :: [Entry] -> [ReceivedTx] -> [(Id 'KTx, Either AdmissionRefusal Admission)]
admitted = admittedBy (\_ _ -> Right ())


admittedBy
    :: (BookState -> Id 'KTx -> Either ActorRefusal ())
    -> [Entry]
    -> [ReceivedTx]
    -> [(Id 'KTx, Either AdmissionRefusal Admission)]
admittedBy checkActor canonical txs =
    [ (i, verdict)
    | (i, _, verdict) <-
        admitReceived
            checkActor
            (Map.fromList [(txId h, received e) | e@(h, _) <- canonical])
            [(txId (authoredHeader (receivedAuthored tx)), tx) | tx <- txs]
    ]


factAfter :: Word64 -> Text -> BookState -> IO (Entry, BookState)
factAfter seed description state =
    either (fail . show) (pure . result) (recordFact (historyEnv seed) state request)
    where
        result c = ((committedTx c, toList (committedEvents c)), committedState c)
        request = RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力"


-- | 帳簿の作成と、その後に続く二つの Tx、作成の直後から分かれた Tx。
data Books = Books {
    created :: Entry
    , second :: Entry
    , third :: Entry
    , branch :: Entry
    }


books :: IO Books
books = do
    h <- recording \r -> () <$ commit r "create book" \e s -> createBook e s createRequest
    entry <- case map (fmap toList) (historyTxs h) of
        [one] -> pure one
        other -> fail ("expected one Tx, got " <> show (length other))
    (a, afterA) <- factAfter 301 "A" (historyState h)
    (b, _) <- factAfter 302 "B" afterA
    (c, _) <- factAfter 303 "C" (historyState h)
    pure (Books entry a b c)


idOf :: Entry -> Id 'KTx
idOf = txId . fst
