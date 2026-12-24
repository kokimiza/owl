{- | 期限の一覧（設計書 6.27, FR-DLN-003）。

帳簿の状態（納税者の属性・契約台帳・完了記録）と、帳簿が採用した法令の
規則の組から、期間内の期限を根拠付きで導出する。税務系の規則は課税期間の
属性が指す規則の組（'profileRules'）から供給し、その組を採用していなければ
税務系の期限は出さず、足りない組の版を示す（黙って別の版で代用しない）。
-}
module Query.DeadlineView
    ( DeadlineView (..)
    , deadlineView
    , upcomingDeadlines
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import Data.Time.Calendar (Day)

import Domain.Book.Context (deadlineRuleSets)
import Domain.Book.State
    ( BookState
    , bookContracts
    , bookDeadlines
    , bookTaxpayer
    )
import Domain.Contract (findAllContracts)
import Domain.Deadline
    ( Deadline (..)
    , completionOn
    , deriveContractDeadlines
    , deriveTaxDeadlines
    , findCompletion
    )
import Domain.LegalRule (RuleSetVersion)
import Domain.Taxpayer (findTaxpayer)


data DeadlineView = DeadlineView {
    viewDeadlines :: [Deadline]
    , viewMissingRuleSets :: [RuleSetVersion]
    -- ^ 属性が指すが帳簿に採用されていない規則の組の版。
    , viewHasTaxpayer :: Bool
    }
    deriving stock (Eq, Show)


-- | 期間 [from, until] の期限を期限日の順に返す。完了記録は期限に付けて示す。
deadlineView :: Day -> Day -> BookState -> DeadlineView
deadlineView from end state =
    DeadlineView {
        viewDeadlines = sortOn deadlineDueOn (taxDeadlines <> contractDeadlines)
        , viewMissingRuleSets = missing
        , viewHasTaxpayer = maybe False (const True) taxpayer
        }
    where
        taxpayer = findTaxpayer (bookTaxpayer state)
        (unadopted, supplied) = partitionEithers (deadlineRuleSets state)
        missing = nubOrd unadopted
        taxDeadlines =
            [ markCompleted deadline
            | (profile, rules) <- supplied
            , deadline <- deriveTaxDeadlines from end rules [profile]
            ]
        contractDeadlines =
            map markCompleted $
                deriveContractDeadlines from end (findAllContracts (bookContracts state))
        markCompleted deadline =
            deadline {
                deadlineCompletedOn =
                    completionOn <$> findCompletion (deadlineKey deadline) (bookDeadlines state)
                }


-- | 期限だけが要る場合の近道。
upcomingDeadlines :: Day -> Day -> BookState -> [Deadline]
upcomingDeadlines from end = viewDeadlines . deadlineView from end
