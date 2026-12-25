{- | プレゼンター：前払・前受の期間配分（@owl schedule apportionments@・@owl schedule apportionment@、設計書 6.34.5）。

配った額と残りに、配分の割合・丸める前の値・条件を記録した Tx を添える。
契約から計算した額で、元帳の残高ではないことを必ず示す。
-}
module Interface.Presenter.Contract.Apportionment
    ( presentApportionments
    , presentApportionment
    , presentSeveral
    , presentApportionmentCandidates
    , apportionmentDocument
    , apportionmentNote
    )
where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn)
import Domain.Book.State (BookState, bookContracts)
import Domain.Contract
import Domain.Contract.Apportionment
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Contract.Apportionment
import Interface.Catalog.Contract.Schedule (decimalText)
import Interface.Catalog.Journal.JournalList (groupDigits, moneyText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Contract.Schedule (roundingText)
import Interface.Presenter.Table (renderTable)
import Query.ApportionmentView
import Query.Export (ExportDocument (..), ExportFormat (..), ExportTable (..), ExportValue (..))


-- | 配分ごとの、配った額と残り。最後に、前払と前受のそれぞれの残りの合計を示す。
presentApportionments :: Language -> BookState -> Day -> [ApportionmentView] -> [Text]
presentApportionments lang state day views = case listed of
    [] -> tellEmpty lang : omitted
    _ ->
        tellListHeading lang (T.show day)
            : apportionmentTable lang state listed
                <> foldMap totals [PaidInAdvance, ReceivedInAdvance]
                <> omitted
                <> [apportionmentNote lang]
    where
        listed = filter (not . isRetracted) views
        omitted =
            [ tellRetractedNote lang (T.show n)
            | let
                n = length views - length listed
            , n > 0
            ]
        totals side =
            [ tellTotals
                lang
                (total (map snd parts))
                (sideText lang side)
                (total (foldMap both parts))
                (total (map fst parts))
            | let
                parts = [remainingWithinYear v | v <- listed, sideOf v == side]
            , not (null parts)
            ]
        both (within, later) = [within, later]
        total = moneyText lang . functionalMoney . sum . map minor


apportionmentTable :: Language -> BookState -> [ApportionmentView] -> [Text]
apportionmentTable lang state views =
    renderTable
        ( map
            ($ lang)
            [ tellColContract
            , tellColNumber
            , tellColTitle
            , tellColCounterparty
            , tellColSide
            , tellColFrom
            , tellColTo
            , tellColTotal
            , tellColAllocated
            , tellColUnexpired
            ]
        )
        [ [ idOf state view
          , T.show (apportionmentNumber (apportionmentAsOf view))
          , titleOf view
          , fromMaybe (tellNoValue lang) (apportionedCounterparty view)
          , sideText lang (sideOf view)
          , T.show (rangeStart (servicePeriod terms))
          , T.show (rangeEnd (servicePeriod terms))
          , yen (toMoney (apportionedTotal terms))
          , yen (allocatedSoFar view)
          , yen (apportionmentBalance (apportionmentReference view) (apportionmentAsOf view))
          ]
        | view <- views
        , let
            terms = termsOf view
        ]


-- | 一つの配分：条件・答え（配った額と残り）・月ごとの額と根拠。
presentApportionment :: Language -> BookState -> [Id 'KTx] -> ApportionmentView -> [Text]
presentApportionment lang state known view =
    [ tellTitle lang (idOf state view) (T.show (apportionmentNumber a)) (titleOf view)
    , tellCounterparty lang (fromMaybe (tellNoValue lang) (apportionedCounterparty view))
    , tellTerms
        lang
        (T.show (rangeStart (servicePeriod terms)))
        (sideText lang (sideOf view))
        (T.show (rangeEnd (servicePeriod terms)))
        (money (toMoney (apportionedTotal terms)))
    , tellMethod
        lang
        (basisText lang (apportionmentBasis terms))
        (roundingText lang (apportionmentRounding terms))
    , tellRecordedIn lang (txText (apportionedIn view))
    ]
        <> case apportionmentStatus a of
            ApportionmentRetracted reason -> [tellRetracted lang (reasonToText reason) (txText (standingChangedIn view))]
            EndedEarly on _ reason ->
                tellEnded lang (T.show on) (reasonToText reason) (txText (standingChangedIn view)) : answer
            Apportioning -> answer
    where
        a = apportionmentAsOf view
        terms = termsOf view
        money = moneyText lang
        txText = maybe (tellNotRecorded lang) (displayIdAmong known)
        reference = apportionmentReference view
        (within, later) = remainingWithinYear view
        answer =
            [ tellAllocated lang (money (allocatedSoFar view)) (T.show (allocatedThrough reference))
            , tellUnexpired lang (money (apportionmentBalance reference a))
            , tellWithinYear lang (money later) (money within)
            ]
                <> [ tellResidual lang (money (difference residual refund)) (money refund) (money residual)
                   | (residual, refund) <- toList (residualAtEnd a)
                   ]
                <> [T.empty]
                <> renderTable
                    (map ($ lang) [tellColDay, tellColAllocated, tellColUnexpired, tellColShare, tellColExact])
                    [ [ T.show (lineThrough l)
                      , yen (lineAllocated l)
                      , yen (lineUnexpired l)
                      , shareText (elapsedUnits (lineShare l)) (totalUnits (lineShare l))
                      , decimalText exactPlaces (exact (lineFigure l))
                      ]
                    | l <- apportionedLines a
                    ]
                <> [T.empty, apportionmentNote lang]
        exactPlaces = 4
        difference x y = functionalMoney (minor x - minor y)
        allocatedThrough day = case apportionmentStatus a of
            EndedEarly on _ _ -> min (addDays (-1) on) day
            _ -> day


-- | 一つの契約に配分がいくつもあるとき。選ばずに並べ、一つを見る方法を示す。
presentSeveral :: Language -> BookState -> [ApportionmentView] -> [Text]
presentSeveral lang state views =
    apportionmentTable lang state (filter (not . isRetracted) views)
        <> [ tellRetractedNote lang (T.show n)
           | let
                n = length (filter isRetracted views)
           , n > 0
           ]
        <> [tellSeveral lang (idOf state view) | view <- take 1 views]
        <> [apportionmentNote lang]


-- | 語に合う契約が一つに決まらないときの候補。
presentApportionmentCandidates :: Language -> BookState -> Text -> [ApportionmentView] -> [Text]
presentApportionmentCandidates lang state word = \case
    [] -> [tellNotFound lang word]
    views ->
        tellCandidates lang word
            : map NE.head (NE.group [tellCandidate lang (idOf state view) (titleOf view) | view <- views])


-- | 月ごとの配分を一行ずつの表にする。取り消した配分は含めない。
apportionmentDocument :: Language -> BookState -> [ApportionmentView] -> ExportDocument
apportionmentDocument lang state views =
    ExportDocument {
        documentKind = apportionmentDocumentKind
        , documentFormat = ExportCsv
        , documentTable = Just (ExportTable headers headers rows)
        , documentJson = Nothing
        , documentText = Nothing
        , documentRows = Just (length rows)
        , documentOmissions = []
        }
    where
        headers =
            map
                ($ lang)
                [ tellColContract
                , tellColNumber
                , tellColTitle
                , tellColSide
                , tellColDay
                , tellColAllocated
                , tellColUnexpired
                , tellColShare
                , tellColExact
                ]
        rows =
            [ [ ValueText (idOf state view)
              , ValueInteger (toInteger (apportionmentNumber (apportionmentAsOf view)))
              , ValueText (titleOf view)
              , ValueText (sideText lang (sideOf view))
              , ValueText (T.show (lineThrough l))
              , ValueInteger (minor (lineAllocated l))
              , ValueInteger (minor (lineUnexpired l))
              , ValueText (shareText (elapsedUnits (lineShare l)) (totalUnits (lineShare l)))
              , ValueText (decimalText exactPlaces (exact (lineFigure l)))
              ]
            | view <- views
            , l <- apportionedLines (apportionmentAsOf view)
            ]
        exactPlaces = 4


apportionmentNote :: Language -> Text
apportionmentNote = tellNote


idOf :: BookState -> ApportionmentView -> Text
idOf state = displayContractIn (bookContracts state) . contractId . apportionedContract


titleOf :: ApportionmentView -> Text
titleOf = contractTitle . contractContent . apportionedContract


termsOf :: ApportionmentView -> ApportionmentTerms
termsOf = apportionmentTerms . apportionmentAsOf


sideOf :: ApportionmentView -> ApportionmentSide
sideOf = apportionmentSide . termsOf


yen :: Money -> Text
yen = groupDigits . minor


sideText :: Language -> ApportionmentSide -> Text
sideText lang = \case
    PaidInAdvance -> tellPrepaid lang
    ReceivedInAdvance -> tellReceived lang


basisText :: Language -> ApportionmentBasis -> Text
basisText lang = \case
    ByDay -> tellByDay lang
    ByCalendarMonth -> tellByMonth lang
    ByContractMonth CountFirstMonth -> tellByMonthCounted lang
    ByContractMonth SkipFirstMonth -> tellByMonthSkipped lang
