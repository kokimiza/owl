{- | 分岐の解決と、裏書きの権限（eyrie の設計書 11.3）。

裏書きは、失効した端末の記録のうち、ほかの端末が受け取っていたものを残すためのもので、上に積まれた記録がすべて裏書きになる。
登録まで記帳で裏書きできると、記帳した端末が気付かないまま、失効した端末の足した端末やパスキーを認めてしまう。
-}
module Domain.Authority.Endorsement
    ( mayResolve
    , mayEndorse
    , mayEndorseEnrolment
    , needsOwnerToEndorse
    )
where

import Data.Set qualified as Set

import Domain.Authority


{- | 分岐を解決してよいか。利用者がパスキーで承認するか、承認が任意なら、管理する端末が許しを使う。

許しは、使った権限として渡される。承認を必須に変えた後や、それと並行して書いた解決では、使えない。
-}
mayResolve :: Uses p -> Bool
mayResolve uses =
    mayEndorse uses
        && ( not (Set.null (approversIn uses))
                || Unattended `Set.member` usedIn uses && Manage `Set.member` usedIn uses
           )


-- | 祖先の、ふつうの記録を裏書きするか。閲覧だけの端末の記録は、数えない。
mayEndorse :: Uses p -> Bool
mayEndorse uses = isEachAuthenticated uses && any (`Set.member` usedIn uses) [Write, Manage, Recovery]


-- | 祖先の登録も裏書きするか。Owner の端末が Owner の承認を付けて書いたか、復旧の鍵を使った記録だけ。
mayEndorseEnrolment :: Uses p -> Bool
mayEndorseEnrolment uses =
    isEachAuthenticated uses
        && ( Recovery `Set.member` usedIn uses
                || Manage `Set.member` usedIn uses && not (Set.null (ownersApprovingIn uses))
           )


{- | 裏書きに Owner か復旧の鍵が要る変更か。サインインのほかの、すべての登録。

サインインは、本人のパスキーと端末の両方で始めるもので、新しい端末や鍵を足さない。
-}
needsOwnerToEndorse :: Change p -> Bool
needsOwnerToEndorse = \case
    Enrolling permissions _ _ -> case subjectOf permissions of
        Just (Session {}) -> False
        _ -> True
    EnrollingSuccessor _ -> True
    Revoking _ -> False
    Withdrawing _ _ -> False
    HandingKey _ _ -> False
