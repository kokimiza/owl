-- | コントローラー：スマートフォンのパスキーの登録（設計書 6.25.8）。最初の登録・招待による参加・復旧で共通。
module Interface.Controller.Actor.Enroll
    ( enrollPasskey
    )
where

import Data.Text (Text)
import System.IO (stderr)

import Data.Text.IO qualified as TIO

import Domain.Actor (ActorId, NewCredential, OrganizationId)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Actor (passkeyDisclosureText)
import Interface.Catalog.Language (Language)


{- | 本人確認の通信で外に出る情報を示してから（FR-ACT-008）パスキーを登録し、
新しいパスキーと、Tx への所有の証明を得る手順を返す（AU12）。
-}
enrollPasskey
    :: Language
    -> OrganizationId
    -> ActorId
    -> Text
    -- ^ 利用者の表示名
    -> Text
    -- ^ パスキーのラベル
    -> IO (Either PasskeyFailure (NewCredential, ProofCeremony))
enrollPasskey lang organization actor name label = do
    TIO.hPutStrLn stderr (passkeyDisclosureText lang)
    fmap (\(new, stored) -> (new, prove stored))
        <$> registerPasskey passkeyOptions organization actor name label
    where
        prove stored digest = \case
            [(_, credential)] ->
                fmap pure
                    <$> authenticateStoredCredential passkeyOptions organization digest actor credential stored
            _ -> pure (Left PasskeyCredentialInvalid)
