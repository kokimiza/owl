-- | 返済の予定の画面（設計書 6.34.7・11.7、FR-SCH-009）：まとまり・選択・描いた結果。
module Interface.Controller.Contract.TimelineSpec (spec) where

import Data.Foldable (for_)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Text (Text)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (emptyBookState)
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Contract.Timeline
import Interface.Preferences (Theme (..))
import Interface.Presenter.Contract.Timeline
import Interface.View.Contract.Timeline (drawTimeline)
import Query.ScheduleView
import Support.Fixtures (day, expectJust, mkId, pos)
import Support.LoanView (LoanEvent (..), oneYearLoan, thirtyFiveYearLoan)
import Support.Screen (screenLines)


rowsFor :: ScheduleView -> Set Fold -> [TimelineRow]
rowsFor = timelineRows Japanese emptyBookState []


started :: ScheduleView -> Timeline Text
started view = startTimeline (rowsFor view) view


shown :: Timeline Text -> [TimelineRow]
shown t = rowsFor (timelineSchedule t) (timelineOpened t)


chosen :: Timeline Text -> Maybe TimelineRow
chosen t = case drop (timelineSelected t) (shown t) of
    row : _ -> Just row
    [] -> Nothing


drawn :: (Int, Int) -> Timeline Text -> [Text]
drawn size t =
    screenLines
        size
        ( drawTimeline
            Phosphor
            (presentTimeline Japanese emptyBookState [] (timelineSchedule t) (timelineOpened t))
            (maybe (T.empty, foldMap tlDetail (chosen t)) (\record -> (T.empty, [record])) (timelineRecord t))
            (timelineSelected t)
            Nothing
        )


spec :: Spec
spec = describe "6.34.7 返済の予定の画面" $ do
    let
        long = started (thirtyFiveYearLoan [RateRaised])
    it "FR-SCH-009 opens on the next payment, with its year unfolded" $ do
        row <- expectJust "a chosen row" (chosen long)
        tlIsNext row `shouldBe` True
        -- 過ぎた回が 1 行、2026 年は今月の 1 回だけ、残りは年ごとに 1 行
        length (shown long) `shouldBe` 1 + 1 + 1 + (2057 - 2026)
        length (filter tlIsNext (shown long)) `shouldBe` 1
    it "folds and unfolds a year, and keeps the row chosen" $ do
        let
            year = moveTimeline 1 (shown long) long
            unfolded = foldTimeline (shown year) year
        fmap tlFold (chosen year) `shouldBe` Just (Just (PaymentsIn 2027))
        length (shown unfolded) `shouldBe` length (shown long) + 12
        fmap tlFold (chosen unfolded) `shouldBe` Just (Just (PaymentsIn 2027))
        shown (foldTimeline (shown unfolded) unfolded) `shouldBe` shown long
        let
            payment = moveTimeline 1 (shown unfolded) unfolded
        foldTimeline (shown payment) payment `shouldBe` payment
    it "returns to the next payment even when its year has been folded" $ do
        let
            away = moveTimeline (-1) (shown long) long
            folded = foldTimeline (shown away) away
        find tlIsNext (shown folded) `shouldSatisfy` isNothing
        fmap tlIsNext (chosen (seekNextDue (rowsFor (timelineSchedule folded)) folded)) `shouldBe` Just True
    it "stops at both ends, and forgets the record shown for another row" $ do
        let
            recorded = showRecord "TX-1" long
        timelineSelected (moveTimeline (-1000) (shown long) recorded) `shouldBe` 0
        timelineSelected (moveTimeline 1000 (shown long) recorded) `shouldBe` length (shown long) - 1
        timelineRecord recorded `shouldBe` Just "TX-1"
        timelineRecord (moveTimeline 1 (shown long) recorded) `shouldBe` Nothing
    it "puts a change between the payments it falls between, and shows short loans without years" $ do
        let
            short = started (oneYearLoan [RateRaised])
            rows = shown short
        filter (isJust . tlFold) rows `shouldBe` []
        [T.isInfixOf "1.9%" text | Left text <- map tlCells rows] `shouldBe` [True]
        case break (either (const True) (const False) . tlCells) rows of
            (former, _ : later) -> (length former, length later) `shouldBe` (4, 8)
            _ -> expectationFailure "the change is not shown"
    it "UX-006 fits 80 columns and 24 lines: the answer, the warning, the chosen row and its reason" $
        for_ [(80, 24), (120, 40)] \size -> do
            let
                screen = drawn size long
            for_ ["91,856 円を支払う予定", "2,718,708 円に膨らみます", "●  2026-12-28（月）", "× 31/365 ="] \part ->
                (part, any (part `T.isInfixOf`) screen) `shouldBe` (part, True)
    it "shows the record instead of the reason when asked" $
        drawn (80, 24) (showRecord "記録した人" long) `shouldSatisfy` any ("記録した人" `T.isInfixOf`)
    it "FR-SCH-006 marks each past payment by its record, and leads from it to its entry" $ do
        let
            view = thirtyFiveYearLoan []
            settling standing =
                MatchedEntry
                    ( Settlement
                        (Installment 1)
                        (mkId 500)
                        (SettlementPart Principal 1 (pos 60000) :| [SettlementPart Interest 2 (pos 99999)])
                        AgreedInContract
                    )
                    (Just (day 2022 5 27))
                    standing
                    Nothing
            opened standings =
                foldTimeline (shown top) top
                where
                    top = moveTimeline (-1000) (shown start) start
                    start =
                        started
                            view {viewMatches = Map.fromList [(Installment 1, map settling standings) | not (null standings)]}
            firstPayment t = drop 1 (shown t)
        for_
            [ ([], "?", False)
            , ([MatchCounts], "✓", True)
            , ([MatchAwaitsPosting], "…", True)
            , ([MatchUnsupported], "!", True)
            ]
            \(standings, mark, leads) ->
                case firstPayment (opened standings) of
                    row : _ -> do
                        fmap (take 1) (tlCells row) `shouldBe` Right [mark]
                        isJust (tlEntry row) `shouldBe` leads
                    [] -> expectationFailure "no payment is shown"
        let
            paid = moveTimeline 1 (shown (opened [MatchCounts])) (opened [MatchCounts])
        for_ ["過ぎた期日：55 回", "状態：済", "仕訳 JE-", "根拠："] \part ->
            (part, any (part `T.isInfixOf`) (drawn (80, 30) paid)) `shouldBe` (part, True)
    it "tells on a folded year what else happened in it" $ do
        let
            view =
                thirtyFiveYearLoan
                    [ Agreed (TermsAmended (day 2029 4 1) (ChangeRate (19 / 1000)))
                    , Agreed (PrincipalPrepaid (day 2029 5 10) (Prepayment (pos 1000000) KeepPayment PayOnNextDue))
                    ]
            rowsOf =
                [ (T.unwords cells, T.unlines (tlDetail row))
                | row <- shown (started view)
                , Right cells <- [tlCells row]
                ]
            ofYear year = [found | found@(cells, _) <- rowsOf, (year <> "年") `T.isInfixOf` cells]
        case (ofYear "2029", ofYear "2030") of
            ([(label, detail)], [(plain, _)]) -> do
                label `shouldSatisfy` T.isInfixOf "2029年 12回・繰上・変更"
                for_ ["繰上返済 1 回", "1,000,000 円", "利率を 1.9% にする"] \part ->
                    (part, part `T.isInfixOf` detail) `shouldBe` (part, True)
                plain `shouldSatisfy` not . T.isInfixOf "・"
            other -> expectationFailure ("expected one folded row for each year, got " <> show other)
