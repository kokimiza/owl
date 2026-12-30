"""10 台の結合テスト：別々のコンテナの owl 10 台を、実 QUIC（UDP）と mDNS でつなぐ（設計書 9.10.1・6.21.5・13.11）。

使い方：python test/e2e/ten_peers.py [--keep]   （先に just e2e-image でイメージを作る。just e2e はその両方）
  --keep  終わってもコンテナを消さない（失敗の調査用。docker compose -p owl-e2e-ten down で消す）

筋書き（どれかが落ちたら、そこで止めて各端末の様子を示す）：
  1. 1 台目が帳簿を作り、残りの 9 台を 1 台ずつペアリングする。
  2. 全端末が、アドレスを指定せず mDNS で互いを見つけ、どの端末も残りの 9 台すべてを認証する（全結合）。
  3. 10 台がそれぞれ同時に記録し、すべての端末に 10 件が揃う。
  4. 1 台が保存先を走査すると、担当の告知が残りの 9 台に届き、同じ保存先を重複して走査しない。
  5. 全端末の履歴が同じ記録・同じ統合に収まり、その後は変わらない（統合が統合を生み続けない。9.11.7）。
"""

import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor

import two_peers as base
from two_peers import BOOK, Failed, Peer, add_contract, copy_book, create_book, eventually, has_contracts, logs, pair, start_sync

PROJECT = "owl-e2e-ten"
COMPOSE = ["docker", "compose", "-f", str(base.ROOT / "docker" / "e2e" / "compose.ten.yml"), "-p", PROJECT]
COUNT = 10
# 秒。先に参加した端末は後から参加した端末をまだ知らず、最初の接続を断る。知っている端末から構成員の変更を
# 受け取った後、断られた側が間隔（30 秒から倍々）を空けてつなぎ直すまでを含む
MESH_WAIT = 180


def each(peers, action):
    """全端末で同時に行う。一つでも失敗したら、その失敗を投げる。"""
    with ThreadPoolExecutor(len(peers)) as pool:
        return list(pool.map(action, peers))


def device(n):
    container = f"{PROJECT}-peer-{n}"
    address = subprocess.run(
        ["docker", "inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", container],
        capture_output=True, text=True, check=True,
    ).stdout.strip()
    return Peer(f"peer-{n}", address, container)


def pair_all(first, others, recovery):
    for peer in others:
        copy_book(first, peer)
        recovery = pair(first, peer, recovery)
        first.shell("rm -rf /root/backups")


def full_mesh(peers):
    each(peers, start_sync)

    def connected(peer):
        def check():
            # 数えられない項目があると終了コードは 0 以外になる。ここでは認証済みの端末の数だけを見る
            status = peer.owl("sync", "status", "--book", BOOK, ok=False)
            return status.count("authenticated device") == len(peers) - 1, status
        return check

    each(peers, lambda peer: eventually(f"{peer.service} が残りの {len(peers) - 1} 台すべてとつながらない", connected(peer), MESH_WAIT))


def record_everywhere(peers):
    each(peers, lambda peer: add_contract(peer, f"from-{peer.service}."))
    titles = [f"from-{peer.service}." for peer in peers]
    each(peers, lambda peer: eventually(f"{peer.service} に全端末の記録が揃わない", has_contracts(peer, *titles)))


def share_the_scan(peers):
    first, scanner, *rest = peers
    each(peers, lambda peer: peer.shell("mkdir -p /root/shared"))
    first.owl("storage", "add", "local", "/root/shared", "--book", BOOK)
    added = first.owl("storage", "list", "--book", BOOK)
    storage = added.split()[0]

    def knows(peer):
        def check():
            listed = peer.owl("storage", "list", "--book", BOOK)
            return storage in listed, listed
        return check

    # 告知は保存先の登録より先に届くことがある（6.21.5）。走査は登録が届いてから試す
    each([scanner, *rest], lambda peer: eventually(f"{peer.service} に保存先の登録が届かない", knows(peer)))
    scan = ("storage", "scan", "--storage", storage, "--disk", "/root/shared", "--book", BOOK)
    done = scanner.owl(*scan)
    if "candidates" not in done:
        raise Failed(f"担当の端末が走査できない\n{done}")

    def announced(peer):
        """告知の到着はローカルの保存で確かめる（走査して確かめると、届く前の端末が次の担当になってしまう）。"""
        def check():
            held = peer.output("sh", "-c", f"find {BOOK} -name discovery-leases.json -exec cat {{}} +")
            return len(held) > 10, held
        return check

    others = [first, *rest]
    each(others, lambda peer: eventually(f"{peer.service} に担当の告知が届かない", announced(peer)))
    for peer, out in zip(others, each(others, lambda peer: peer.owl(*scan, ok=False))):
        if "Another device holds the discovery lease" not in out:
            raise Failed(f"{peer.service} が、他の端末が担当の保存先を走査した\n{out}")


def settle(peers):
    """全端末が同じ履歴に収まり、そのまま動かない。統合が統合を生み続けていれば、件数が増え続けて落ちる。"""
    def history(peer):
        lines = peer.owl("log", "--book", BOOK).splitlines()
        records = {line.split()[0] for line in lines if line.startswith("TX-")}
        merges = sum("Merge Tx (" in line for line in lines)
        parents = {
            parent
            for line in lines if line.strip().startswith("Parents: ")
            for parent in line.strip().removeprefix("Parents: ").split(", ")
            if parent.startswith("TX-")
        }
        return records, merges, records - parents

    def same():
        histories = each(peers, history)
        # 全員が同じ分岐を持つだけの時点で、統合が済んだとは数えない。
        ids = {frozenset(records) for records, _, _ in histories}
        settled = len(ids) == 1 and all(len(tips) == 1 for _, _, tips in histories)
        return settled, [(len(records), merges, len(tips)) for records, merges, tips in histories]

    eventually("全端末の履歴が揃わない（記録の数・統合の数・先端の数）", same)
    before = each(peers, history)
    time.sleep(10)
    after = each(peers, history)
    if before != after:
        raise Failed(f"揃った後も履歴が変わり続ける：{[(len(r), m) for r, m, _ in after]}")
    records, merges, _ = after[0]
    if merges > len(records) - merges:
        raise Failed(f"統合が多すぎる：記録 {len(records) - merges} 件に統合 {merges} 件")
    print(f"    記録 {len(records) - merges} 件・統合 {merges} 件", flush=True)


def main():
    sys.stdout.reconfigure(encoding="utf-8")
    sys.stderr.reconfigure(encoding="utf-8")
    subprocess.run([*COMPOSE, "down", "--volumes"], check=False, capture_output=True)
    peers = []
    try:
        subprocess.run([*COMPOSE, "up", "-d", "--wait"], check=True)
        peers = [device(n) for n in range(1, COUNT + 1)]
        recovery = create_book(peers[0])
        for name, step in [
            ("9 台のペアリング", lambda: pair_all(peers[0], peers[1:], recovery)),
            ("mDNS での発見と 10 台の全結合", lambda: full_mesh(peers)),
            ("10 台同時の記録と同期", lambda: record_everywhere(peers)),
            ("担当の告知の伝播と、重複しない走査", lambda: share_the_scan(peers)),
            ("同じ一つの履歴への収束", lambda: settle(peers)),
        ]:
            started = time.monotonic()
            step()
            print(f"ok  {name}（{time.monotonic() - started:.0f} 秒）", flush=True)
    except Failed as e:
        print(f"FAILED: {e}", file=sys.stderr)
        logs(peers)
        return 1
    finally:
        if "--keep" not in sys.argv:
            subprocess.run([*COMPOSE, "down", "--volumes"], check=False, capture_output=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
