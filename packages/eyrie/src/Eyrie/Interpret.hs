-- | 形式のコミットを、採否の計算が使う足跡と、規則に渡す中身に読み替える。
module Eyrie.Interpret
    ( Understood (..)
    , Unknown (..)
    , interpret
    , enrolments
    , valuesHeld
    , parentsIn
    )
where

import Control.Monad.Trans.State.Strict (evalState, state)
import Data.Foldable (toList)
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Text (Text)

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Document
import Eyrie.Format.Body
import Eyrie.Format.Commit


data Understood permission event = Understood {
    footprint :: Footprint permission
    , entry :: Maybe (Entry event)
    -- ^ 統合にはない
    }


-- | 利用側が知らない、イベントの型と版（設計書 5.4）。
data Unknown = Unknown Text Int53
    deriving stock (Eq, Show)


interpret
    :: Application permission event state violation
    -> CommitId
    -> Body r
    -> Either Unknown (Understood permission event)
interpret app here body = case bodyContent (referring here body) of
    RootBody _ self said' meta -> do
        entry' <- entryBy (Principal here self) said' meta
        pure (Understood (Footprint here (Root (signed entry') (controls entry'))) (Just entry'))
    EventsBody by (parent, _) said' meta -> do
        entry' <- entryBy (writtenBy by) said' meta
        pure (Understood (Footprint here (Events parent (signed entry') (controls entry'))) (Just entry'))
    MergeBody parents -> Right (Understood (Footprint here (Merge (ids parents))) Nothing)
    ResolutionBody by parents drops meta _ -> do
        let
            entry' = Entry (writtenBy by) [] meta
        pure
            ( Understood
                (Footprint here (Resolution (ids parents) (Map.keysSet drops) (signed entry')))
                (Just entry')
            )
    where
        writtenBy ((enrolling, _), event) = Principal enrolling event
        ids = Map.keysSet . severalToMap
        signed spoke = Signed (spokenBy spoke) (reliesOn app spoke)
        controls spoke = Map.fromList [(n, c) | (n, e) <- zip [0 ..] (spoken spoke), Just c <- [controlOf app e]]
        entryBy who said' meta = (\read' -> Entry who read' meta) <$> decoded said'
        decoded =
            traverse (\t -> maybe (Left (Unknown (typeName t) (typeVersion t))) Right (decodeEvent app t))
                . toList


-- | 抹消できる値を、本文に現れる順の番号で指す。
referring :: CommitId -> Body r -> Body ValueRef
referring here body = evalState (traverse (const (state \n -> (ValueRef here n, n + 1))) body) 0


-- | 直接の親。
parentsIn :: Body r -> Set CommitId
parentsIn body = case bodyContent body of
    RootBody {} -> Set.empty
    EventsBody _ (parent, _) _ _ -> Set.singleton parent
    MergeBody parents -> Map.keysSet (severalToMap parents)
    ResolutionBody _ parents _ _ _ -> Map.keysSet (severalToMap parents)


-- | そのコミットが登録した主体と、登録したイベント。
enrolments
    :: Application permission event state violation -> Understood permission event -> Map Principal event
enrolments app understood =
    Map.fromList
        [ (Principal (identity (footprint understood)) n, e)
        | (n, e) <- zip [0 ..] (foldMap spoken (entry understood))
        , any isEnrolment (controlOf app e)
        ]
    where
        isEnrolment = \case
            Enrol _ -> True
            EnrolForOneUse _ -> True
            _ -> False


-- | 中身のある、抹消できる値の番号。
valuesHeld :: Body Value -> IntSet
valuesHeld body = IntSet.fromAscList [n | (n, value) <- zip [0 ..] (toList body), isJust (contents value)]
