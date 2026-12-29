-- | 分岐を統合する順番（設計書 9.11.7）。
module Domain.Book.Merge.Turn
    ( quietRoundsFor
    , mergeWaitMicrosFor
    )
where

import Data.List (sort)
import Data.Maybe (isJust)

import Domain.Membership (MembershipState, PeerId, currentMember, findAllMembers, memberPeer)


{- | 統合するまで、正本が変わらずにいる巡の数。有効な構成員の Peer ID の順に、一台ごとに 3 巡ずつ長く待つ。

端末が一斉に統合すると、別々の統合 Tx をまた統合し合って終わらない。順番をずらせば、先の端末の統合が届き、
後の端末は統合せずに済む。先の端末がいなければ、次の端末が引き継ぐ。
-}
quietRoundsFor :: PeerId -> MembershipState -> Int
quietRoundsFor peer membership = 1 + 3 * length (takeWhile (/= peer) turns)
    where
        turns =
            sort
                [memberPeer m | m <- findAllMembers membership, isJust (currentMember (memberPeer m) membership)]


{- | 取り込んでから統合するまでの待ち（マイクロ秒。eyrie 設計書 11.10）。

2 秒待ち、順番ごとに 0.5 秒ずつ長くする。先の端末の統合が届けば、後の端末は統合せずに済む。
-}
mergeWaitMicrosFor :: PeerId -> MembershipState -> Int
mergeWaitMicrosFor peer membership = 2000000 + 500000 * turnIndex
    where
        turnIndex = (quietRoundsFor peer membership - 1) `div` 3
