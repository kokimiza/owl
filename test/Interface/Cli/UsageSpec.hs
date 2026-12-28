{- | 使い方に書いたことが、実際に受け付けられるか（UX-001・UX-012、設計書 11.2）。

使い方（"Interface.Cli.Usage"）の記法を読み、省ける部分・選べる語を一つずつ変えた引数を作って、引数の読み方に通す。
使い方だけにあるオプションや、使えない組み合わせがあれば、その引数を示して落ちる。
-}
module Interface.Cli.UsageSpec (spec) where

import Data.Char (isAsciiLower, isDigit)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List (inits, tails)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Interface.Cli (Command, Invocation (..), parseCommand)
import Interface.Cli.Usage (commandForms, usageTerms)


-- | 書き方の部分。
data Part
    = Word Text
    | -- | 省ける部分（選べる書き方の列）
      Optional [[Part]]
    | -- | どれか一つ
      OneOf [[Part]]
    | -- | 繰り返せる部分
      Repeated Part
    | -- | 値を取るオプション（値と一緒に繰り返す）
      Valued Text Text
    deriving stock (Eq, Show)


-- | 書き方を部分に分ける。閉じる括弧で止まり、残りを返す。
partsOf :: Text -> ([[Part]], Text)
partsOf = go [] []
    where
        go done current input = case T.uncons (T.stripStart input) of
            Nothing -> (finish done current, "")
            Just (c, rest)
                | c `elem` ("])" :: String) -> (finish done current, rest)
                | c == '|' -> go (reverse current : done) [] rest
                | c == '[' -> group Optional rest
                | c == '(' -> group OneOf rest
            _ ->
                let
                    (word, rest) = wordOf (T.stripStart input)
                    (value, afterValue) = wordOf (T.stripStart rest)
                in
                    if "--" `T.isPrefixOf` word && startsValue rest
                        then repeatable (Valued word) value afterValue
                        else repeatable Word word rest
            where
                group make rest =
                    let
                        (alternatives, following) = partsOf rest
                    in
                        case T.stripPrefix "..." following of
                            Just more -> go done (Repeated (make alternatives) : current) more
                            Nothing -> go done (make alternatives : current) following
                repeatable make word rest = case T.stripSuffix "..." word of
                    Just one -> go done (Repeated (make one) : current) rest
                    Nothing -> go done (make word : current) rest
        finish done current = reverse (reverse current : done)
        startsValue rest = case T.uncons (T.stripStart rest) of
            Just (c, _) -> c `notElem` ("[](|" :: String) && c /= ')' && not ("--" `T.isPrefixOf` T.stripStart rest)
            Nothing -> False


-- | 空白か、対応のない閉じ括弧までを一つの語とする（語の中の @[…]@ は語の一部）。
wordOf :: Text -> (Text, Text)
wordOf input = T.splitAt (go (0 :: Int) 0 (T.unpack input)) input
    where
        go depth n = \case
            [] -> n
            c : rest
                | c == ' ' && depth == 0 -> n
                | c `elem` ("])" :: String) && depth == 0 -> n
                | c == '[' -> go (depth + 1) (n + 1) rest
                | c == ']' -> go (depth - 1) (n + 1) rest
                | otherwise -> go depth (n + 1) rest


-- | 最初が基本の引数、続きが一か所ずつ変えた引数。
variants :: [Part] -> [[Text]]
variants parts = concatMap basic options : changed
    where
        options = map choices parts
        basic = concat . take 1
        changed =
            [ concatMap basic earlier <> other <> concatMap basic later
            | (earlier, here : later) <- zip (inits options) (tails options)
            , other <- drop 1 here
            ]


choices :: Part -> [[Text]]
choices = \case
    Word word -> spelled Nothing word
    Valued option value -> map (option :) (spelled (Just option) value)
    Optional alternatives -> [] : concatMap variants alternatives
    OneOf alternatives -> concatMap variants alternatives
    Repeated part ->
        let
            once = choices part
        in
            once <> [again <> again | again <- take 1 (filter (not . null) once)]


-- | 一語の書き方の例。共通の部分（@CONTENT@ など）は、その中身を展開する。
spelled :: Maybe Text -> Text -> [[Text]]
spelled option word
    | Just value <- lookup (fromMaybe "" option, word) special = [[value]]
    | Just value <- lookup word samples = [[value]]
    | Just definition <- lookup word usageTerms = concatMap variants (fst (partsOf definition))
    | otherwise = [[one] | part <- T.splitOn "|" word, one <- spelling part]
    where
        spelling part
            | Just value <- lookup part samples = [value]
            | T.all literal part = [part]
            | otherwise = ["<" <> part <> " の例がない>"]
        literal c = isAsciiLower c || isDigit c || c `elem` ("-:@" :: String)


-- | オプションによって意味が違う語の例。
special :: [((Text, Text), Text)]
special =
    [ (("--answer", "CONDITION=yes|no"), "condition=yes")
    , (("--factor", "KIND:yes|no:NOTE"), "nature:yes:文")
    ]


samples :: [(Text, Text)]
samples =
    [ ("A", "a")
    , ("ACC", "1011")
    , ("ACCOUNT", "1011")
    , ("ACCOUNT[:SUB]:dr|cr[:JPY[:CP]]", "1011:dr:1000")
    , ("ACTOR", "ACT-0123abcd")
    , ("ADDR", "192.168.1.20:4433")
    , ("ADDRESS", "東京都")
    , ("ASM", "ASM-0123abcd")
    , ("B", "b")
    , ("ANSWER", "yes:理由")
    , ("BACKUP", "backup")
    , ("C", ",")
    , ("CHECK=REASON", "CHK-OBS-01=理由")
    , ("CLOSE", "CLS-0123abcd")
    , ("CLR", "CLR-0123abcd")
    , ("CODE", "1011")
    , ("COL", "日付")
    , ("CON", "CON-0123abcd")
    , ("CONTRACT", "CTR-0123abcd")
    , ("CP", "CP-0123abcd")
    , ("DATE", "2026-01-31")
    , ("DEC", "DEC-0123abcd")
    , ("DEST", "dest")
    , ("DIR", "dir")
    , ("DIM", "製品")
    , ("AXIS", "dept")
    , ("DIM=VALUE", "製品=A")
    , ("DPT", "営業")
    , ("DPT=DPT", "営業=本部")
    , ("VALUE", "A")
    , ("ENTITY", "事業")
    , ("ENTITY-KIND", "法人")
    , ("EVD", "EVD-0123abcd")
    , ("EVIDENCE", "EVD-0123abcd")
    , ("EVT", "EVT-0123abcd")
    , ("FIGURE-KEY", "key")
    , ("FILE", "file")
    , ("FY", "FY2026")
    , ("FY:ACCOUNT:JPY", "FY2025:1011:100")
    , ("FY=REASON", "FY2025=理由")
    , ("HOST", "host")
    , ("ID", "EVT-0123abcd")
    , ("IMP", "IMP-0123abcd")
    , ("ITEM", "OBS-0123abcd")
    , ("JE", "JE-0123abcd")
    , ("JE/N", "JE-0123abcd/1")
    , ("JPY", "1000")
    , ("KEY", "key")
    , ("KIND", "売上")
    , ("KIND[,KIND]", "journal,evidence")
    , ("LABEL", "電話")
    , ("LINE", "1011:dr:1000")
    , ("LINE-NO=JPY", "1=1000")
    , ("LINK", "LNK-0123abcd")
    , ("MONTHS", "1")
    , ("N", "2")
    , ("NAME", "名前")
    , ("NAME:MISSTATEMENT:BENCHMARK:AMOUNT", "利益:100:1000:50")
    , ("NAME=VALUE", "割合=1")
    , ("NAME@V", "policy@1")
    , ("NAME[@VERSION]", "名前@1")
    , ("NEW", "EVD-0123abce")
    , ("NEW-CODE", "1012")
    , ("NEW-NAME", "新しい名前")
    , ("NEW_DIR", "out")
    , ("NEW_FILE", "out.csv")
    , ("NUMBER", "T1234567890123")
    , ("N[,N]", "1,2")
    , ("OBL", "OBL-0123abcd")
    , ("OBS", "OBS-0123abcd")
    , ("OFF", "OFF-0123abcd")
    , ("OLD", "EVD-0123abcd")
    , ("ORIGINAL", "OBS-0123abce")
    , ("PARENT", "1010")
    , ("PATH", "path")
    , ("PEER", "PEER-0123abcd")
    , ("PERCENT", "3.65")
    , ("PERIOD", "2026-01")
    , ("level:JPY", "level:1000")
    , ("prepay:N", "prepay:2")
    , ("LINE=JPY", "2=1000")
    , ("principal:JPY", "principal:1000")
    , ("PREFIX", "prefix")
    , ("RATE:BASE:TAX", "10:1000:100")
    , ("REASON", "理由")
    , ("REC", "REC-0123abcd")
    , ("REGION", "region")
    , ("RELATION[,RELATION]", "evidenced-by,clears")
    , ("REPORT", "RPT-0123abcd")
    , ("RES", "AST-0123abcd")
    , ("RPT", "RPT-0123abcd")
    , ("RTN", "RTN-0123abcd")
    , ("RULE", "rule")
    , ("RULE@VERSION", "rule@1")
    , ("STO", "STO-0123abcd")
    , ("SUB", "SUB-0123abcd")
    , ("SUBJECT", "EVT-0123abcd")
    , ("T", "収益計上")
    , ("TARGET", "JE-0123abcd/1:2=1000")
    , ("TEXT", "文")
    , ("TIP", "TX-0123abcd")
    , ("TITLE", "契約")
    , ("TPL", "TPL-0123abcd")
    , ("TREATMENT", "収益計上")
    , ("TX", "TX-0123abcd")
    , ("URL", "https://example.com")
    , ("VERSION", "1")
    , ("WAIVER", "WVR-0123abcd")
    , ("YYYY", "2026")
    , ("YYYY-MM", "2026-01")
    , ("ZONE", "Asia/Tokyo")
    , ("error:ASM[,ASM]", "error:ASM-0123abcd")
    , ("other:TEXT", "other:文")
    , ("policy:NAME@V", "policy:policy@1")
    ]


spec :: Spec
spec = describe "UX-001 UX-012 11.2 使い方" $
    for_ [minBound .. maxBound :: Command] \command ->
        it ("every form shown for " <> show command <> " is accepted") $
            [ args
            | form <- commandForms command
            , alternative <- fst (partsOf form)
            , args <- variants alternative
            , refused (drop 1 (map T.unpack args))
            ]
                `shouldBe` []
    where
        refused args = case parseCommand args of
            Right (_, OpenTui _) -> True
            result -> isLeft result
