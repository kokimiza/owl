{- | 口座の応用（"Eyrie.Testing.Bank"）を、保存できる形にしたもの。

登録に公開鍵が付き、記録の鍵を渡し、抹消できるメモを持つ。署名は試験専用で、守りにならない。
-}
module Eyrie.Testing.Passbook
    ( Act (..)
    , Passbook
    , passbook
    , banking
    , governing
    , noting
    , erasing
    , approving
    , draftOf
    , signerFor
    , sampleRecordKey
    , sampleDeviceKey
    , custodyOf
    , fastActs
    )
where

import Control.Monad (foldM, guard)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Digest
import Eyrie.Format.Compact
import Eyrie.Testing.Bank

import Eyrie.Definition qualified as Definition


data Act
    = Banking Event
    | -- | 登録なら、その主体の公開鍵も
      Governing (Control Permission) ByteString
    | -- | メモ。中身は状態に入らない
      Noting ValueRef
    | Erasing ValueRef
    | -- | ほかの主体に頼る。承認を得た、という記録
      Approving Principal
    deriving stock (Eq, Show)


type Passbook = Record () Permission Act Balances Problem


passbook :: Application Permission Act Balances Problem
passbook =
    Definition.withCodec fastActs $
        Definition.application
            (Rules {powers = powers bank, chosen = Map.empty, rule = Rule (start bankRule) stepped})
            Definition.Definition {
                Definition.decodeEvent = decoded
                , Definition.controlOf = \case
                    Governing c _ -> Just c
                    _ -> Nothing
                , Definition.reliesOn = \entry ->
                    Map.fromListWith Set.union $
                        (spokenBy entry, foldMap needed (spoken entry))
                            : [(who, Set.singleton Approve) | Approving who <- spoken entry]
                , Definition.erases = \case
                    Erasing ref -> Set.singleton ref
                    _ -> Set.empty
                , Definition.checkSignature = \act message signature -> case act of
                    _ | signatureScheme signature /= sampleScheme -> UnknownScheme
                    Governing _ key | signatureBytes signature == signedWith key message -> Genuine
                    _ -> Forged
                }
    where
        stepped at entry s = foldM (acted at) s (spoken entry)
        acted at s = \case
            Banking e -> step bankRule at [e] s
            Governing _ _ -> Right s
            Noting _ -> Right s
            Approving _ -> Right s
            Erasing ref
                | knows at (valueIn ref) -> Right s
                | otherwise -> Left (UnknownValue (valueIn ref))
        needed = \case
            Governing _ _ -> Set.singleton Manage
            _ -> Set.singleton Write


sampleScheme :: Text
sampleScheme = "sample/1"


signedWith :: ByteString -> SignedMessage -> ByteString
signedWith key (SignedMessage message) = hashFor "sample-signature" [key, message]


signerFor :: ByteString -> Signer
signerFor key = Signer sampleScheme (pure . Right . signedWith key)


sampleRecordKey :: Int -> Maybe RecordKey
sampleRecordKey n = recordKey (BA.convert (BS.replicate 32 (fromIntegral n)))


sampleDeviceKey :: Int -> Maybe DeviceKey
sampleDeviceKey n = deviceKey (BA.convert (BS.replicate 32 (fromIntegral n)))


-- | これらの鍵だけを持つ置き場。
custodyOf :: RecordName -> [RecordKey] -> Custody
custodyOf name keys =
    Custody {
        findKey = \wanted -> pure (Right (Map.lookup wanted held))
        , findDeviceKey = pure (Right (sampleDeviceKey 200))
        }
    where
        held = Map.fromList [(name', key) | key <- keys, Just name' <- [nameOfKey name key]]


draftOf :: NonEmpty (Typed Plain) -> Draft
draftOf acts = Definition.draft acts Null


typed :: Text -> Document r -> Typed r
typed kind = Typed kind (small' 1)


banking :: Event -> Typed Plain
banking =
    typed "bank" . List . map (Small . small') . numbersOf


numbersOf :: Event -> [Int]
numbersOf = \case
    Deposit a b c -> [0, a, b, c]
    Withdrawal a b c -> [1, a, b, c]
    Bill a b -> [2, a, b]
    Settle a b -> [3, a, b]
    Close a b -> [4, a, b]
    Rename a b -> [5, a, b]
    Administer -> [6]


bankingFrom :: [Int] -> Maybe Event
bankingFrom = \case
    [0, a, b, c] -> Just (Deposit a b c)
    [1, a, b, c] -> Just (Withdrawal a b c)
    [2, a, b] -> Just (Bill a b)
    [3, a, b] -> Just (Settle a b)
    [4, a, b] -> Just (Close a b)
    [5, a, b] -> Just (Rename a b)
    [6] -> Just Administer
    _ -> Nothing


noting :: Text -> Typed Plain
noting text = typed "note" (Redactable (Written text))


erasing :: ValueRef -> Typed Plain
erasing = typed "erase" . valueRefDocument


approving :: Principal -> Typed Plain
approving (Principal commit n) = typed "approve" (valueRefDocument (ValueRef commit n))


governing :: Control Permission -> ByteString -> Typed Plain
governing c key = typed "govern" (List [controlled, Written (toHex key)])
    where
        controlled = case c of
            Enrol e ->
                List
                    [number 0, granted (grants e), maybe Null principal (succeeds e), number (fromEnum (proof e))]
            EnrolForOneUse ps -> List [number 1, granted ps]
            Revoke who -> List [number 2, principal who]
            Withdraw who ps -> List [number 3, principal who, granted ps]
            Entrust name to -> List [number 4, Written (toHex (keyNameBytes name)), List (map recipient (toList to))]
        number = Small . small'
        granted ps = List (map (number . fromEnum) (toList ps))
        principal (Principal commit n) = valueRefDocument (ValueRef commit n)
        recipient = \case
            Enrolled who -> principal who
            EnrolledHere n -> number n


small' :: Int -> Int53
small' n = maybe (small' 0) id (int53 (toInteger n))


decoded :: Typed ValueRef -> Maybe Act
decoded event =
    guard (typeVersion event == small' 1) *> case (typeName event, typedValue event) of
        ("bank", List items) ->
            traverse whole items >>= fmap Banking . bankingFrom
        ("note", Redactable ref) -> Just (Noting ref)
        ("approve", ref) -> (\(ValueRef commit n) -> Approving (Principal commit n)) <$> readValueRef ref
        ("erase", ref) -> Erasing <$> readValueRef ref
        ("govern", List [c, Written key]) -> Governing <$> controlled c <*> fromHex key
        _ -> Nothing
    where
        whole = \case
            Small n -> lookupWhole n
            _ -> Nothing
        lookupWhole n = Map.lookup n wholes
        controlled = \case
            List (Small kind : more) -> case (Map.lookup kind wholes, more) of
                (Just 0, [ps, who, Small how]) ->
                    Enrol <$> (Enrolment <$> granted ps <*> heir who <*> Map.lookup how proofs)
                (Just 1, [ps]) -> EnrolForOneUse <$> granted ps
                (Just 2, [who]) -> Revoke <$> principal who
                (Just 3, [who, ps]) -> Withdraw <$> principal who <*> granted ps
                (Just 4, [Written name, List to]) ->
                    Entrust <$> (fromHex name >>= keyName) <*> (Set.fromList <$> traverse recipient to)
                _ -> Nothing
            _ -> Nothing
        granted :: Document ValueRef -> Maybe (Set Permission)
        granted = \case
            List ps -> Set.fromList <$> traverse (\p -> whole p >>= (`Map.lookup` permissions)) ps
            _ -> Nothing
        heir = \case
            Null -> Just Nothing
            who -> Just <$> principal who
        principal ref = (\(ValueRef commit n) -> Principal commit n) <$> readValueRef ref
        recipient = \case
            n@(Small _) -> EnrolledHere <$> whole n
            who -> Enrolled <$> principal who


proofs :: Map Int53 Proof
proofs = Map.fromList [(small' (fromEnum p), p) | p <- [minBound ..]]


permissions :: Map Int Permission
permissions = Map.fromList [(fromEnum p, p) | p <- [minBound .. maxBound]]


-- | 試験で使う範囲の整数。
wholes :: Map Int53 Int
wholes = Map.fromDistinctAscList [(small' n, n) | n <- [0 .. 100_000]]


-- | 写しに使う形。
fastActs :: FastCodec Permission Act
fastActs =
    FastCodec {
        codecVersion = "passbook/4"
        , packEvent = packAct
        , unpackEvent = unpacked unpackAct
        , packPermission = packWhole . fromEnum
        , unpackPermission = unpacked (unpackWhole >>= orUnfit . (`Map.lookup` permissions))
        }


packAct :: Act -> Packed
packAct = \case
    Banking e -> packWhole 0 <> packMany packWhole (numbersOf e)
    Governing c key -> packWhole 1 <> control c <> packBytes key
    Noting ref -> packWhole 2 <> reference ref
    Erasing ref -> packWhole 3 <> reference ref
    Approving who -> packWhole 4 <> principal who
    where
        reference (ValueRef i n) = packId i <> packWhole n
        principal (Principal i n) = packId i <> packWhole n
        granted = packMany (packWhole . fromEnum)
        control = \case
            Enrol e ->
                packWhole 0
                    <> granted (grants e)
                    <> packMaybe principal (succeeds e)
                    <> packWhole (fromEnum (proof e))
            EnrolForOneUse ps -> packWhole 1 <> granted ps
            Revoke who -> packWhole 2 <> principal who
            Withdraw who ps -> packWhole 3 <> principal who <> granted ps
            Entrust name to -> packWhole 4 <> packBytes (keyNameBytes name) <> packMany recipient to
        recipient = \case
            Enrolled who -> packWhole 0 <> principal who
            EnrolledHere n -> packWhole 1 <> packWhole n


unpackAct :: Unpacking Act
unpackAct =
    unpackWhole >>= \case
        0 -> unpackMany unpackWhole >>= fmap Banking . orUnfit . bankingFrom
        1 -> Governing <$> control <*> unpackBytes
        2 -> Noting <$> reference
        3 -> Erasing <$> reference
        4 -> Approving <$> principal
        _ -> unfit
    where
        reference = ValueRef <$> unpackId <*> unpackWhole
        principal = Principal <$> unpackId <*> unpackWhole
        granted = Set.fromList <$> unpackMany (unpackWhole >>= orUnfit . (`Map.lookup` permissions))
        control =
            unpackWhole >>= \case
                0 -> Enrol <$> (Enrolment <$> granted <*> unpackMaybe principal <*> proof')
                1 -> EnrolForOneUse <$> granted
                2 -> Revoke <$> principal
                3 -> Withdraw <$> principal <*> granted
                4 -> Entrust <$> (unpackBytes >>= orUnfit . keyName) <*> (Set.fromList <$> unpackMany recipient)
                _ -> unfit
        proof' = unpackWhole >>= orUnfit . (`lookup` [(fromEnum p, p) | p <- [minBound ..]])
        recipient =
            unpackWhole >>= \case
                0 -> Enrolled <$> principal
                1 -> EnrolledHere <$> unpackWhole
                _ -> unfit
