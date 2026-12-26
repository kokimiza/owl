# 6.22. Membership（組織と端末）

組織（Organization）は鍵と構成員の単位、端末（Peer）は OWL が動作する個々の端末である。どちらも納税者（6.18）・帳簿・利用者（Actor）とは別の概念とする。個人事業主なら、通常は 1 組織 = 1 納税者である。

## 6.22.1. Membership 集約

```haskell
data Membership = Membership                  -- 集約ルート（組織ごとに一つ）
  { organizationId :: OrganizationId
  , epoch :: Epoch                            -- 構成員の世代。追加・失効・権限の変更ごとに増える
  , members :: Map PeerId Member }

data Member = Member                          -- 子
  { peerId :: PeerId
  , signingKey :: PublicKey                   -- Ed25519。端末ごと
  , role :: Owner | Bookkeeper | Viewer
  , permissions :: Set Permission             -- 例：WriteAccounting, ManageMembership, RetrieveEvidence
  , grantedAt :: Epoch
  , revokedAt :: Maybe (Epoch, Reason) }
```

- 端末の追加・権限の変更・失効は、`ManageMembership` の権限を持つ端末が署名したイベントとして記録する（FR-MEM-005）。読込時にも、Membership の Tx の作成者がその Epoch で `ManageMembership` を持っていたことを確かめる。
- Epoch は組織の作成時に 1 で、構成員の変更を記録した Tx の次の Epoch から変更が効く（変更の Tx 自体は変更前の Epoch で作る）。Epoch は Tx の署名対象に含める（9.3）。受信した Tx の正当性は「Tx を作った時点の Epoch で、その端末が有効だったか」で判定する。
- 権限は役割から導く。`Owner` は `WriteAccounting`・`ManageMembership`・`RetrieveEvidence` のすべて、`Bookkeeper` は `WriteAccounting` と `RetrieveEvidence`、`Viewer` は `RetrieveEvidence` だけを持つ。
- 失効した端末の記録は消さない。再登録（MB3）は新しい署名鍵と鍵交換鍵で行い、古い Epoch の記録は古い鍵で判定できるよう、端末ごとの登録の区間をすべて残す。署名鍵・鍵交換鍵の再利用は、同じ端末でも他の端末でも拒否する。
- `OrganizationCreated` は Organization Root 鍵の公開鍵を記録する。Root 鍵の署名による復旧（`RecoverOwner`）は、新しい Owner を登録し、それまで有効だった他の端末をすべて失効させる（Root 鍵の保持が最終の権限であり、全端末を失った場合の手順であるため。9.8.5）。

## 6.22.2. 失効の判定

```haskell
validAt :: Membership -> PeerId -> Epoch -> Either MembershipError Member
```

- Tx の Epoch が、端末の失効の Epoch より前でなければ無効とする（9.11.6）。
- 失効した端末の Tx のうち、失効の Epoch より前の Epoch のものは、次のいずれかの場合に限って有効とする（FR-MEM-003、DEC-043）。Epoch は書いた端末が選べる値なので、Epoch だけでは失効後に作られた Tx と見分けられないため。
  - 失効を記録した Tx（`PeerRevoked`、または復旧の `OwnerRecovered`）の祖先にある。失効させた端末が、失効の時点で受け取っていた Tx である。
  - 失効した端末以外の端末が書いた、Tx の Epoch で有効な Tx の祖先にある（裏書き）。その端末が受け取り、それを基に記録していた Tx である。端末が失効を知る前に受け取った Tx を基に記録すれば裏書きになるので、失効が全端末に届くまでの間は、この経路で受け入れられうる（失効を伝えるまでの遅れに固有の窓で、なくせない）。
  - 統合 Tx は裏書きに数えない。統合 Tx は誰が作っても同じ内容で、作った端末を示さない。失効した端末が、自分の並行する Tx どうしを統合しても作れる。統合 Tx の上に、失効していない別の端末が Tx を記録すれば、それが裏書きになる。
- どちらでもない Tx は、作成の時点を確かめられないので `RevokedPeer` として Quarantine に残し、正本に入れない。他の端末が中継しても同じ判定で拒否する。
- 失効の Epoch 以降の Tx は Quarantine で拒否する（9.11.6）。
- Epoch の番号は、一つの系列の中でだけ比べられる。失効と並行する系列でも構成員が変わっていれば、その系列の Epoch は失効の Epoch と同じか、それより大きくなりうる。そこで、失効の Tx の子孫でない Tx は、名乗る Epoch によらず、上の二つの条件で判定する。
- 失効すると、データ暗号化鍵を新しい版に更新し（9.8.4）、以後の記録は失効した端末が復号できない鍵で暗号化する。既に取得された平文や鍵を遠隔で消去できるとは表示しない（FR-MEM-004）。

## 6.22.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| MB1 | 少なくとも一つの有効な `Owner` を残す（最後の Owner は失効できない。先に別の Owner を加える） | FR-MEM-002 |
| MB2 | 構成員の変更は、変更時点で `ManageMembership` を持つ有効な端末の署名でだけ受け付ける。記帳など、ほかの記録に混ぜた変更も同じ。受け取るときと帳簿を開くときに、祖先だけを再生した Membership で判定する | FR-MEM-005 |
| MB3 | 失効は取り消せない。同じ端末を戻す場合は新しい鍵で再登録する | FR-MEM-003 |
| MB4 | 分岐中（9.11.7）の構成員の変更は、安全に確定できない限り拒否する | FR-DST-009 |
| MB5 | 発見しただけの端末（mDNS）を構成員として扱わない。登録（ペアリング）だけが構成員を作る | FR-MEM-001 |

## 6.22.4. ペアリング

1. 既存の端末（`ManageMembership` を持つ端末）で `owl peer invite [--role owner|bookkeeper|viewer]` を実行し、一回限りの招待コード（組織 ID・帳簿 ID・招待 ID・招待の秘密・期限・招待した端末のアドレス）を表示して、参加を待つ。役割の既定は `bookkeeper`。招待の秘密は招待したプロセスのメモリにだけ置き、記録するのはハッシュだけである。そのプロセスが終われば招待は使えなくなり、新しい招待を発行する。
2. 新しい端末で `owl peer join <コード>` を実行する。新しい端末には帳簿の複製（バックアップの復元など）があることが前提で、複製がなければ参加を拒否する。正本そのものの転送は同期（9.11）が担う。新しい端末は Peer 署名鍵と鍵交換鍵を生成し、公開鍵を招待の秘密で認証して送る（9.10.3）。
3. 招待した端末の利用者が指紋を確かめて承認したら、既存の端末が `PeerAdded`（新しい Epoch）に署名し、DEK・EEK の全版を新しい端末の鍵交換公開鍵で包んで渡す（9.8.3）。
4. 招待コードは一度使ったら無効になる。期限（既定 15 分、最大 24 時間）を過ぎた招待も拒否する。失敗した試行は `PeerInvitationFailed` として記録し、5 回失敗した招待は無効になる。

## 6.22.5. コマンドとイベント

| コマンド | イベント |
| --- | --- |
| `CreateOrganization`（帳簿の作成時） | `OrganizationCreated`（最初の端末を Owner とする） |
| `InvitePeer` | `PeerInvited`（招待 ID・期限・招待の秘密のハッシュ。秘密そのものは含めない） |
| `AddPeer` | `PeerAdded` |
| `ChangePeerRole` | `PeerRoleChanged` |
| `RevokePeer` | `PeerRevoked`（同じ Tx で `DataKeyRotated`） |
| `RecoverOwner` | `OwnerRecovered`（Organization Root 鍵の署名。9.8.5）。利用者のパスキーの初期化を求めたときは同じ Tx に `ActorCredentialsReset`（6.25） |
| `RotateDataKey` | `DataKeyRotated`（鍵そのものは含めず、版だけ。包んだ鍵は `KeyEnvelope` オブジェクトとして正本に置く。9.8.3） |

## 6.22.6. テスト観点

- 失効の Tx の祖先にある Tx と、他の有効な端末の Tx の祖先にある Tx は、遅れて届いても受け入れる。どちらでもない失効した端末の Tx は、失効前の Epoch を名乗っていても、他の端末が中継しても拒否する。失効後の Epoch の Tx は拒否する。
- 権限のない端末による構成員の変更、最後の Owner の失効、失効の取消を拒否する。
- 分岐中の構成員の変更を拒否する。
- 失効後の記録が新しい鍵の版で暗号化される。
