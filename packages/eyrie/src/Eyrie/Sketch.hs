{- | コミットのうち、確かめて採否を決めるのに要る分だけ（設計書 6.4）。

本文から作ったら、本文は手放す。どの欄も作るときに計算し終え、本文も、読む途中のバイト列もつかまない（NFR-EYR-014）。
-}
module Eyrie.Sketch
    ( Sketch (..)
    , sketch
    , entriesOf
    , entryOf
    , together
    )
where

import Control.Monad ((<$!>))
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Interpret
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store


data Sketch permission event = Sketch {
    keeping :: !Kept
    , outlined :: !(Maybe (Footprint permission))
    -- ^ 知らない型を含むなら、分かる所だけ。それも分からなければ、ない
    , enrolling :: !(Map Principal event)
    , signers :: ![Principal]
    -- ^ 確かめるまでは、名乗っているだけである
    , restsOn :: !(Set CommitId)
    , rootly :: !(Maybe RootSecret)
    -- ^ 根なら、記録の秘密
    , claim :: !(Maybe Claim)
    -- ^ 写しから読んだものは、もう確かめてあるので、ない
    }


sketch
    :: Application permission event state violation
    -> Map Path IntSet
    -> Commit Unverified
    -> Sketch permission event
sketch app at commit =
    Sketch {
        keeping =
            Kept
                (bodyName body)
                (unknownPart read')
                (foldMap (foldMap (erases app) . spoken) (understood read' >>= entry))
                (length body)
                at
        , outlined = footprint <$!> understood read'
        , enrolling =
            foldMap (enrolments app) (if unknownPart read' == Nothing then understood read' else Nothing)
        , signers = let who = signersIn here body in foldr seq who who
        , restsOn = parentsIn body
        , rootly = case bodyContent body of
            RootBody secret' _ _ _ -> Just $! secret'
            _ -> Nothing
        , claim = Just $! claimOf commit
        }
    where
        here = identityOf commit
        body = bodyOf commit
        read' = understand app here body


-- | 手元にあるコミットの、規則に渡す中身。
entriesOf
    :: Application permission event state violation
    -> Map CommitId (Commit standing)
    -> Map CommitId (Entry event)
entriesOf app = Map.mapMaybeWithKey (entryOf app)


entryOf
    :: Application permission event state violation -> CommitId -> Commit standing -> Maybe (Entry event)
entryOf app i commit = understood (understand app i (bodyOf commit)) >>= entry


-- | 同じコミットの、別の写し。
together :: Sketch permission event -> Sketch permission event -> Sketch permission event
together a b = a {keeping = (keeping a) {copies = Map.union (copies (keeping a)) (copies (keeping b))}}
