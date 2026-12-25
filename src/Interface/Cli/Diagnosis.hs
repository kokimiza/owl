{- | 受け付けなかった引数の、どこを直せばよいか（UX-001・UX-019、設計書 11.2）。

引数の読み方（'parseCommand'）は、受け付けないことだけを返す。ここでは、使い方（"Interface.Cli.Usage"）と見比べ、
一か所だけ変えた引数を読み直して、直すところを一つ選ぶ。選べなければ、書き方だけを示す。
-}
module Interface.Cli.Diagnosis
    ( explainMisuse
    )
where

import Control.Applicative (asum)
import Data.Char (isAsciiLower)
import Data.Either (isRight)
import Data.List (find, inits, intersect, tails, (\\))
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Cli (Command, LaunchError (..), Misuse (..), parseCommand)
import Interface.Cli.Usage (commandForms, usageTerms)


-- | サブコマンドの誤りに、直すところと、当てはまる書き方を付ける。ほかの誤りは変えない。
explainMisuse :: [String] -> LaunchError -> LaunchError
explainMisuse args = \case
    CommandUsage command ->
        let
            given = map T.pack args
            forms = formsFor given command
        in
            Misused (misuseOf given forms) forms
    -- 帳簿のフォルダの名前と読んだ語が、コマンドの打ち間違いのとき
    ExtraArgument _ | Just word <- mistyped -> UnknownCommand word
    UnknownOption option | T.pack option `elem` everyOption, Just word <- mistyped -> UnknownCommand word
    other -> other
    where
        mistyped = case args of
            word : _ | looksLikeCommand word -> Just word
            _ -> Nothing
        looksLikeCommand word = length word > 1 && all (\c -> isAsciiLower c || c == '-') word && take 1 word /= "-"
        everyOption =
            [ bare w
            | command <- [minBound .. maxBound]
            , form <- commandForms command
            , w <- T.words form
            , isOption (bare w)
            ]


{- | 引数の始めの語に合う書き方。決まった語が最も多く合うものに絞る（@owl report ledger …@ なら元帳だけ）。
二語目からが合わなければ、コマンドのすべての書き方。
-}
formsFor :: [Text] -> Command -> [Text]
formsFor given command
    | longest > 1 = [form | (n, form) <- matching, n == longest]
    | otherwise = forms
    where
        forms = commandForms command
        matching =
            [ (length fixed, form)
            | form <- forms
            , let
                fixed = fixedWords form
            , fits fixed
            ]
        longest = maximum (0 : map fst matching)
        fits fixed = length fixed <= length given && and (zipWith (\w g -> g `elem` T.splitOn "|" w) fixed given)
        fixedWords = takeWhile isFixed . drop 1 . T.words
        isFixed word = T.all (\c -> isAsciiLower c || c == '-' || c == '|') word && not ("-" `T.isPrefixOf` word)


misuseOf :: [Text] -> [Text] -> Misuse
misuseOf given forms
    | any (`elem` ["--help", "-h"]) given = HelpAsked
    | Just option <- find (`notElem` known) used = NotUsedHere option
    | Just option <- find valueless used = NeedsValue option
    | Just needed <- nonEmpty (requiredEverywhere \\ used) = NeedsOptions needed
    | otherwise = fromMaybe NoSuchForm (asum (map refused (zip (inits given) (tails given))))
    where
        expanded = map (T.words . expandTerms) forms
        used = filter isOption given
        known = ["--book", "--actor", "--approve"] <> concatMap (filter isOption . map bare) expanded
        -- 値を取るオプションと、書き方に示した値
        valued = [(bare o, bare v) | form <- expanded, (o, v) <- followed form, isOption (bare o), startsValue v]
        valueless option =
            option `elem` map fst valued
                && or [maybe True isOption v | (o, v) <- followedMaybe given, o == option]
        requiredEverywhere = case map (filter isOption . outsideChoices) expanded of
            [] -> []
            one : others -> foldl' intersect one others
        -- 使わないフラグか、外すか値だけを変えれば読めるオプションなら、直すところはそこ
        refused = \case
            (earlier, option : value : later)
                | isOption option
                , not (isOption value)
                , option `elem` map fst valued
                , any accepted ((earlier <> later) : [earlier <> (option : other : later) | other <- examples option]) ->
                    Just (RefusesValue option value)
            (earlier, option : later) | isOption option, accepted (earlier <> later) -> Just (NotUsedHere option)
            _ -> Nothing
        accepted = isRight . parseCommand . map T.unpack
        examples option =
            concat [T.splitOn "|" v | (o, v) <- valued, o == option]
                <> ["2026-01-31", "2026-01", "1", "1:1:1", "1011:dr:1", "JE-00000000/1:1=1", "yes:-"]


isOption :: Text -> Bool
isOption = ("--" `T.isPrefixOf`)


-- | 隣り合う語の組。
followed :: [Text] -> [(Text, Text)]
followed ws = zip ws (drop 1 ws)


followedMaybe :: [Text] -> [(Text, Maybe Text)]
followedMaybe ws = zip ws (map Just (drop 1 ws) <> [Nothing])


-- | 書き方の記法（括弧と繰り返し）を除いた語。
bare :: Text -> Text
bare = T.dropWhileEnd (`elem` ("])." :: String)) . T.dropWhile (`elem` ("[(" :: String))


startsValue :: Text -> Bool
startsValue v = not (any (`T.isPrefixOf` v) ["-", "[", "(", "|"])


-- | 省ける部分とどれかを選ぶ部分を除いた語。
outsideChoices :: [Text] -> [Text]
outsideChoices = go (0 :: Int)
    where
        go depth = \case
            [] -> []
            w : rest
                | depth == 0, not (opens w) -> w : go 0 rest
                | otherwise -> go (depth + count "[(" w - count "])" w) rest
        opens w = any (`T.isPrefixOf` w) ["[", "("]
        count brackets = T.length . T.filter (`elem` (brackets :: String))


-- | 書き方の中の共通の部分（@DECISION@ など）を、その中身に置き換える。前後の括弧は残す。
expandTerms :: Text -> Text
expandTerms = T.unwords . map expand . T.words
    where
        expand word = case lookup (bare word) usageTerms of
            Just definition
                | "--" `T.isInfixOf` definition ->
                    let
                        (before, rest) = T.breakOn (bare word) word
                    in
                        before <> expandTerms definition <> T.drop (T.length (bare word)) rest
            _ -> word
