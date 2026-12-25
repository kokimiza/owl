-- | 保存オブジェクトを読めない理由（9.2.2・9.11.6）。
module Infrastructure.Crypto.ObjectFailure
    ( ObjectFailure (..)
    , describeFailure
    )
where


{- | 保存オブジェクトを復号・検証できない理由。隔離の理由はこの種類だけで決め、説明の文では判断しない。
説明の文は利用者に見せるためのもの。
-}
data ObjectFailure
    = -- | 形が壊れている
      BrokenObject String
    | -- | この OWL が知らない形式・暗号方式（更新すれば読める）
      NewerObject String
    | -- | 別の帳簿・別のオブジェクトのもの
      ForeignObject
    | -- | 復号か検証に要る鍵を、この端末がまだ持っていない
      KeyNotHeld
    | -- | 鍵の置き場を読めない（一時的な失敗。オブジェクトの良し悪しは分からない）
      KeyStoreUnreadable
    | -- | 持っている鍵で復号できない
      NotDecryptable String
    | -- | 正規形でない
      NotCanonical String
    | -- | 署名者の鍵で検証できない
      SignatureRejected String
    deriving stock (Eq, Show)


describeFailure :: ObjectFailure -> String
describeFailure = \case
    BrokenObject detail -> detail
    NewerObject detail -> detail <> "。OWL を更新すること"
    ForeignObject -> "帳簿またはオブジェクトの ID が違う"
    KeyNotHeld -> "帳簿の鍵がこの端末に登録されていない"
    KeyStoreUnreadable -> "E-CRY-001 KeyStoreUnavailable"
    NotDecryptable detail -> detail
    NotCanonical detail -> detail
    SignatureRejected detail -> detail
