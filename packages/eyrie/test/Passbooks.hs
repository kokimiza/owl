-- | 記録の試験で使う、口座の記録の組み立て。
module Passbooks
    ( bookName
    , theFounder
    , theDeputy
    , custodian
    , founded
    , foundedOn
    , foundingFor
    , opening
    , openingAs
    , Book
    , secondMethod
    , elder
    , younger
    , openingWith
    , says
    , saysAs
    , deposits
    , dismissing
    , note
    , answers
    , Answers
    , onDisk
    , ran
    , stored
    , sealedIn
    , everyEnd
    , withValues
    , outcome
    , sole
    , entryIn
    )
where

import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Test.Hspec (Expectation, shouldBe)
import Test.QuickCheck (generate)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Digest
import Eyrie.Establish (createRecord)
import Eyrie.Format.Commit (Commit, Standing (..), Value (..), bodyOf, identityOf, openCommit)
import Eyrie.Format.Pack
import Eyrie.Open (openRecord)
import Eyrie.Record (CommitRef (..), Done (..), heads)
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (expected, theRecord)


bookName :: RecordName
bookName = theRecord


key :: Int -> RecordKey
key = expected "記録の鍵" . sampleRecordKey


custodian :: Custody
custodian = custodyOf bookName (map key [1, 2])


theFounder, theDeputy :: Passbook -> Principal
theFounder r = Principal (rootOf r) 0
theDeputy r = Principal (rootOf r) 1


-- | 二つの端末と、記録の鍵と、口座 0 に 100。
foundingFor :: RecordName -> Draft
foundingFor name =
    draftOf
        ( governing (Enrol (Enrolment rights Nothing ItsSignature)) "founder"
            :| [ governing (Enrol (Enrolment rights Nothing ItsSignature)) "deputy"
               , governing
                    (Entrust (expected "鍵の名前" (nameOfKey name (key 1))) (Set.fromList (map EnrolledHere [0, 1])))
                    ""
               , banking (Deposit 0 0 100)
               ]
        )
    where
        rights = Set.fromList [Write, Manage]


outcome :: Show e => Either e (Done a) -> IO a
outcome =
    either (fail . show) (\o -> if null (warnings o) then pure (result o) else fail (show (warnings o)))


foundedOn :: Store -> IO (Either (AppendFailure Permission Problem) (Done Passbook))
foundedOn store = createRecord passbook custodian store bookName 0 (signerFor "founder") (foundingFor bookName)


founded :: Store -> IO Passbook
founded store = foundedOn store >>= outcome


openingWith :: Custody -> Store -> IO (Either OpenFailure (Done Passbook))
openingWith = openRecord passbook


opening :: Store -> IO Passbook
opening = openingAs passbook


openingAs :: Book -> Store -> IO Passbook
openingAs book store = openRecord book custodian store >>= outcome


type Book = Application Permission Act Balances Problem


-- | 試験だけの、二つ目のダイジェストの方式（FR-EYR-108）。
secondMethod :: DigestName
secondMethod = "sample/commit/1"


twoDigests :: Digests
twoDigests =
    standardDigests {
        methods = Map.insert secondMethod (hashFor "sample-digest" . pure) (methods standardDigests)
        }


-- | どちらの方式も読める。書くのは、elder は今までの方式、younger は新しい方式。
elder, younger :: Book
elder = passbook {digests = twoDigests}
younger = passbook {digests = twoDigests {forNew = secondMethod}}


entryIn :: Passbook -> CommitId -> IO (Maybe (Entry Act))
entryIn r i = readEntry r (CommitRef i) >>= either (fail . show) pure


sole :: Passbook -> IO CommitId
sole r = case Set.toList (heads r) of
    [one] -> pure one
    several -> fail ("先端が一つではない：" <> show several)


says
    :: Passbook -> NonEmpty (Typed Plain) -> IO (Either (AppendFailure Permission Problem) (Done Passbook))
says r acts = sole r >>= \h -> saysAs "founder" (theFounder r) r h acts


saysAs
    :: ByteString
    -> Principal
    -> Passbook
    -> CommitId
    -> NonEmpty (Typed Plain)
    -> IO (Either (AppendFailure Permission Problem) (Done Passbook))
saysAs who principal r parent acts = append r (CommitRef parent) principal (signerFor who) (draftOf acts)


deposits :: Int -> Passbook -> IO Passbook
deposits n r =
    foldl'
        (\earlier i -> earlier >>= (`says` pure (banking (Deposit 0 0 i))) >>= outcome)
        (pure r)
        [1 .. n]


-- | もう一つの端末を失効させ、新しい鍵を自分に渡す。
dismissing :: Passbook -> NonEmpty (Typed Plain)
dismissing r =
    governing (Revoke (theDeputy r)) ""
        :| [ governing
                ( Entrust
                    (expected "鍵の名前" (nameOfKey bookName (key 2)))
                    (Set.singleton (Enrolled (theFounder r)))
                )
                ""
           ]


-- | メモを一つ書き、その値の所在を返す。
note :: Text -> Passbook -> IO (Passbook, ValueRef)
note text r = do
    r' <- says r (noting text :| []) >>= outcome
    h <- sole r'
    pure (r', ValueRef h 0)


-- | 利用側に見える答えのすべて。
type Answers = (Set CommitId, Map CommitId (Judgement Permission Problem), Reading Balances Problem)


answers :: Passbook -> Answers
answers r = (heads r, judgements (calculated r), reading (calculated r))


onDisk :: Disk -> (Store -> IO a) -> IO (a, Disk)
onDisk disk act = withDisk NoMishap disk act >>= ran


ran :: Ran a -> IO (a, Disk)
ran r = either (fail . show) (\a -> pure (a, leaves r)) (answer r)


-- | ディスクのファイルから、鍵を持つ者が開けるコミットのすべて。
stored :: Disk -> [Commit Unverified]
stored = map fst . opened


-- | ディスクにある封筒。まとめたファイルの中のものも含む。
sealedIn :: Disk -> [(CommitId, ByteString)]
sealedIn disk = [(identityOf commit, envelope) | (commit, envelope) <- opened disk]


opened :: Disk -> [(Commit Unverified, ByteString)]
opened disk =
    [ (commit, envelope)
    | bytes <- toList (filesOf disk)
    , envelope <- bytes : fst (readPack bytes)
    , k <- [1, 2]
    , Right commit <- [openCommit (methods twoDigests) (key k) bookName envelope]
    ]


-- | ディスクのどこかに残っている、中身のある値。
withValues :: Disk -> [Plain]
withValues disk = [value | commit <- stored disk, Just (_, value) <- contents <$> toList (bodyOf commit)]


-- | 操作のどこで止まっても失敗しても、電源断の後でも、残ったディスクを調べる。
everyEnd :: Disk -> (Store -> IO (Either e a)) -> (Maybe a -> Disk -> Expectation) -> Expectation
everyEnd disk act check = do
    calm <- withDisk NoMishap disk act
    either (const False) (either (const False) (const True)) (answer calm) `shouldBe` True
    for_ [kind n | n <- [0 .. operations calm], kind <- [StopBefore, StopAfter, FullAt, FaultAt]] \mishap -> do
        end <- withDisk mishap disk act
        let
            done = either (const Nothing) (either (const Nothing) Just) (answer end)
        check done (leaves end)
        for_ [1 .. 3 :: Int] \_ -> generate (loseUnsynced (leaves end)) >>= check done
