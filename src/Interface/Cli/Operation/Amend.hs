-- | 記録の種別で訂正の操作を選ぶ構文。
module Interface.Cli.Operation.Amend
    ( amendOperation
    )
where

import Data.Text qualified as T

import Application.Port.Ingestion.RelinkObservation (RelinkObservationRequest (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Clearing
import Interface.Cli.Operation.Decision
import Interface.Cli.Operation.Fact
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


{- | @owl amend <ID> …@：記録の種別（表示形式の接頭辞）で訂正の操作を選ぶ（FR-COR-*、設計書 11.2）。
続く引数は選んだ操作と同じ。

* @JE@：@--method correct|adjust <判断>@（仕訳を訂正・差額修正する判断。@owl decide new@）
* @EVT@：@--correct|--add-info <内容>@（@owl event revise@）
* @DEC@：@<対象>… <判断> --because@（@owl decide supersede@）
* @CLR@：@<科目> --date --to … --reason@（@owl clear correct@）
* @OBS@：@<EVT> --reason@（対応付けた事実を付け替える）
-}
amendOperation :: [String] -> Maybe (FilePath, Operation)
amendOperation = \case
    record : rest -> case takeWhile (/= '-') record of
        "JE" | (before, "--method" : method : after) <- break (== "--method") rest -> do
            option <- lookup method [("correct", "--correct"), ("adjust", "--adjust")]
            decisionOperation (["new", record, option, record] <> before <> after)
        "EVT" -> factEditOperation ("revise" : record : rest)
        "DEC" -> decisionOperation ("supersede" : record : rest)
        "CLR" -> clearOperation ("correct" : record : rest)
        "OBS" -> do
            (book, a) <- parsed [] [] ["--reason"] rest
            fmap (book,) $ case positional a of
                [fact] ->
                    reasoned a ((OnIngestion . RelinkObservationOp) .: RelinkObservationRequest (T.pack record)) fact
                _ -> Nothing
        _ -> Nothing
    [] -> Nothing
    where
        (f .: g) x y = f (g x y)
