-- | 同じ操作の列を OWL と eyrie の両方に渡す。生成では、正しい端末の操作に、失効を知らないふりをした記録と、権限のない記録を混ぜる。
module Telling
    ( Told (..)
    , tell
    , isTellable
    , stories
    , fewer
    , adoptedBy
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Domain.Actor.Registry (ActorRole, ApprovalPolicy (..))
import Domain.Membership (MemberRole)
import Eyrie
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Books
import Lineages
import Story


data Told = Told {
    story :: Story
    , books :: Books
    , lineages :: Lineages
    , sound :: Set Int
    -- ^ 祖先だけを受け取った端末が受け入れる記録
    }


nothingTold :: Told
nothingTold = Told [] noBooks noLineages Set.empty


add :: Told -> Deed -> Told
add told d =
    Told (story told <> [d]) books' (commitDeed (isUnited books' (number d)) d (lineages told)) sound'
    where
        sound'
            | all (`Set.member` sound told) (after d)
                && isAdmitted (Map.lookup (number d) (verdictsWithin books' (number d))) =
                Set.insert (number d) (sound told)
            | otherwise = sound told
        isAdmitted = maybe False (either (const False) (const True))
        books' = recordDeed d (books told)


tell :: Story -> Told
tell = foldl' add nothingTold


-- | 統合の指定が、どれも OWL の統合の規則に合っているか。
isTellable :: Told -> Bool
isTellable told = and [isUnited (books told) (number d) | d <- story told, Unite <- [act d]]


adoptedBy :: Told -> Map Int (Judgement Right' ())
adoptedBy told =
    foldMap
        (Map.fromList . map (\(i, j) -> (numberOf i, j)) . Map.toList . judgements)
        (judgedSoFar (lineages told))


-- | 子のない操作を一つ除いた列。
fewer :: Story -> [Story]
fewer ds =
    [ kept
    | d <- reverse ds
    , act d /= Found
    , all (notElem (number d) . after) ds
    , let
        kept = filter ((/= number d) . number) ds
    , isTellable (tell kept)
    ]


stories :: Gen Story
stories = do
    n <- sized \size' -> chooseInt (3, max 4 (min 16 (size' `div` 5 + 4)))
    story <$> go n (add nothingTold (Deed 0 [] 0 Nameless Found))
    where
        go 0 told = pure told
        go n told = do
            d <- deed told
            let
                next = add told d
            -- 統合できない組なら、一方の系列を残す解決にする
            if isTellable next
                then go (n - 1 :: Int) next
                else do
                    kept <- elements (after d)
                    go (n - 1) (add told d {act = Keep kept, by = by d})


deed :: Told -> Gen Deed
deed told = do
    joining <- if length tips > 1 then frequency [(3, pure True), (7, pure False)] else pure False
    parents <-
        if joining
            then take 2 <$> shuffle tips
            else (: []) <$> frequency [(3, elements tips), (2, elements (Set.toList (sound told)))]
    let
        live = Map.elems (liveBefore parents (lineages told))
        devices = [(n, rights) | rights <- live, IsDevice n <- Set.toList rights]
        people = [(p, rights) | rights <- live, IsPerson p <- Set.toList rights]
        keys = [(p, k) | (p, k) <- keysKnown, any (Set.member (KeyOf p k)) live]
        sessions = [(p, s) | d <- done, SignIn p _ s <- [act d], any (Set.member (SessionOf p (by d) s)) live]
        keysKnown = [(p, k) | d <- done, (p, k) <- addedKeys (act d)]
        writers = [n | (n, rights) <- devices, Set.member Write rights]
        managers = [n | (n, rights) <- devices, Set.member Manage rights]
        everyone = Set.toList (Set.fromList (0 : [n | d <- done, n <- namedDevices (act d)]))
        absent n = n `notElem` map fst devices
        some fallback xs = if null xs then fallback else elements xs
    chosen <-
        if joining
            then pure Unite
            else
                frequency
                    ( [ (9, pure Enter)
                      , (3, AddDevice <$> some (chooseInt (0, 5)) (filter absent [0 .. 5]) <*> role)
                      , (3, ChangeRole <$> some (elements everyone) (map fst devices) <*> role)
                      , (3, RevokeDevice <$> some (elements everyone) (map fst devices))
                      ,
                          ( 1
                          , Recover
                                <$> some (pure size') (filter absent [0 .. 5])
                                <*> frequency [(3, pure Nothing), (1, resetting people)]
                          )
                      , (3, Register <$> chooseInt (0, 2) <*> personRole)
                      , (1, SetPolicy <$> elements [ApprovalRequired, ApprovalRequired, ApprovalOptional])
                      ]
                        <> [ (n, g)
                           | not (null people)
                           , (n, g) <-
                                [ (1, ChangePersonRole . fst <$> elements people <*> personRole)
                                , (2, Retire . fst <$> elements people)
                                , (4, (`AddKey` size') . fst <$> elements people)
                                ]
                           ]
                        <> [ (n, g)
                           | not (null keys)
                           , (n, g) <-
                                [(2, uncurry RevokeKey <$> elements keys), (3, (\(p, k) -> SignIn p k size') <$> elements keys)]
                           ]
                        <> [(1, SignOut . snd <$> elements sessions) | not (null sessions)]
                    )
    writer <-
        frequency
            [ (9, some (elements everyone) (if isAdministrative chosen then managers else writers))
            , (1, elements everyone)
            ]
    who <- case chosen of
        Recover _ _ -> pure Nameless
        Unite -> pure Nameless
        _ ->
            frequency
                ( [(4, pure Nameless)]
                    <> [(1, Named . fst <$> elements people) | not (null people)]
                    <> [(2, uncurry InSession <$> elements sessions) | not (null sessions)]
                    <> [(4, uncurry ApprovedWith <$> elements keys) | not (null keys)]
                )
    pure (Deed size' parents (case chosen of Recover n _ -> n; _ -> writer) who chosen)
    where
        done = story told
        size' = length done
        tips =
            Set.toList
                ( Set.difference
                    (sound told)
                    (Set.fromList (foldMap after (filter ((`Set.member` sound told) . number) done)))
                )
        role = arbitraryBoundedEnum :: Gen MemberRole
        personRole = arbitraryBoundedEnum :: Gen ActorRole
        resetting people = if null people then pure Nothing else (\(p, _) -> Just (p, size')) <$> elements people
        isAdministrative = \case
            AddDevice _ _ -> True
            ChangeRole _ _ -> True
            RevokeDevice _ -> True
            _ -> False


addedKeys :: Act -> [(Person, Key)]
addedKeys = \case
    AddKey p k -> [(p, k)]
    Recover _ (Just (p, k)) -> [(p, k)]
    _ -> []


namedDevices :: Act -> [Device]
namedDevices = \case
    AddDevice n _ -> [n]
    Recover n _ -> [n]
    _ -> []
