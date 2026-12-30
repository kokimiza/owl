"""2 台の結合テスト：別々のコンテナの owl を、実 QUIC（UDP）と mDNS でつなぐ（設計書 13.11、要件定義 8.22・8.23）。

使い方：python test/e2e/two_peers.py [--keep] [--ipv6]   （先に just e2e-image でイメージを作る。just e2e はその両方）
  --keep  終わってもコンテナを消さない（失敗の調査用。docker compose -p owl-e2e down で消す）
  --ipv6  IPv4 を無効にした IPv6 だけの LAN で動かす（docker/e2e/compose.ipv6.yml を重ねる）

筋書き（どれかが落ちたら、そこで止めて両端末のログを示す）：
  1. ペアリング（9.10.3）：A が帳簿を作り、バックアップを B に復元し、B が招待コードで参加する。
     指紋は両側で同じ値が示される（AC-084）。
  2. 発見と同期（9.11、AC-083、AC-088）：中央のサーバーを置かず、アドレスを指定せず mDNS で互いを見つけ、A の記録が B に、B の記録が A に届く。
  3. 原本の取得（9.11.8、FR-EVD-011）：区切り（64 KiB）より大きい 1 MiB の原本を、B が A から取り寄せ、内容が一致する。
  4. 切断と再接続（AC-088）：B をネットワークから外した間に両側で記録し、つなぎ直すと両方の記録が両側に揃う。
  5. 失効（6.22、AC-084）：A が B を失効させた後に B が作った記録は、A の正本に入らない。

テストは英語の表示（OWL_LANG=en）の文言で結果を読む。文言の正本は messages/cli/*/en.json。
"""

import queue
import re
import subprocess
import sys
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent.parent
IPV6 = "--ipv6" in sys.argv
COMPOSE = [
    "docker", "compose", "-f", str(ROOT / "docker" / "e2e" / "compose.yml"),
    *(["-f", str(ROOT / "docker" / "e2e" / "compose.ipv6.yml")] if IPV6 else []),
    "-p", "owl-e2e",
]
# 待ち受けるアドレス（IPv6 だけの LAN では IPv6 の全アドレス）
LISTEN = "[::]:4433" if IPV6 else "0.0.0.0:4433"
BOOK = "/root/book"
SYNC_WAIT = 90  # 秒。Anti-Entropy の周期より短く、mDNS の告知と接続の確立には十分な長さ


class Failed(Exception):
    pass


class Peer:
    def __init__(self, service, address, container=None):
        self.service = service
        self.address = address
        self.container = container or f"owl-e2e-{service}-1"

    @property
    def endpoint(self):
        """相手が接続に使うアドレスとポート（IPv6 は角括弧で囲む）。"""
        return f"[{self.address}]:4433" if IPV6 else f"{self.address}:4433"

    def owl(self, *args, ok=True):
        """owl を一度動かし、標準出力と標準エラーをまとめて返す。"""
        done = subprocess.run(
            ["docker", "exec", self.container, "owl", *args],
            check=False, capture_output=True,
            text=True,
            encoding="utf-8",
            timeout=120,
        )
        out = done.stdout + done.stderr
        if ok and done.returncode != 0:
            raise Failed(f"{self.service}: owl {' '.join(args)} が終了コード {done.returncode} で失敗した\n{out}")
        return out

    def terminal(self, *args):
        """端末が要る操作（復旧コードの確認・招待の承認）を、コンテナの中の疑似端末で動かす。"""
        command = " ".join(["owl", *args])
        return Terminal(["docker", "exec", "-i", self.container, "script", "-qefc", command, "/dev/null"])

    def output(self, *argv):
        return subprocess.run(
            ["docker", "exec", self.container, *argv], capture_output=True, text=True, check=True
        ).stdout

    def shell(self, command):
        subprocess.run(["docker", "exec", self.container, "sh", "-c", command], check=True, timeout=60)


class Terminal:
    """疑似端末の向こうの owl に、出力を待って答える（expect の最小限）。

    問い（Approve? [y/N] など）は改行なしで出るので、行ではなく届いた分ずつ読み、たまった出力から探す。
    """

    def __init__(self, argv):
        self.process = subprocess.Popen(
            argv, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.STDOUT
        )
        self.chunks = queue.Queue()
        self.seen = ""
        self.searched = 0
        threading.Thread(target=self._read, daemon=True).start()

    def _read(self):
        while True:
            chunk = self.process.stdout.read1(4096)
            if not chunk:
                break
            self.chunks.put(chunk.decode("utf-8", "replace").replace("\r", ""))
        self.chunks.put(None)

    def expect(self, pattern, timeout=120):
        """前に見つけたところより後ろから @pattern@ を探す（複数行にまたがってよい）。"""
        deadline = time.monotonic() + timeout
        compiled = re.compile(pattern, re.M)
        while True:
            found = compiled.search(self.seen, self.searched)
            if found:
                self.searched = found.end()
                return found
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise Failed(f"{pattern!r} が {timeout} 秒以内に現れない。ここまでの出力：\n{self.safe_output()}")
            try:
                chunk = self.chunks.get(timeout=remaining)
            except queue.Empty:
                continue
            if chunk is None:
                raise Failed(f"{pattern!r} の前に終わった。ここまでの出力：\n{self.safe_output()}")
            self.seen += chunk

    def safe_output(self):
        return re.sub(r"(?m)^(?:[a-z]+ ){23}[a-z]+\s*$", "[hidden]", self.seen)

    def send(self, text):
        self.process.stdin.write((text + "\n").encode("utf-8"))
        self.process.stdin.flush()

    def finish(self, timeout=120):
        code = self.process.wait(timeout=timeout)
        while True:
            chunk = self.chunks.get(timeout=5)
            if chunk is None:
                break
            self.seen += chunk
        try:
            self.process.stdin.close()
        except OSError:
            pass
        return code, self.safe_output()


def eventually(what, check, timeout=SYNC_WAIT):
    """同期は非同期に進むので、条件が満たされるまで待つ。満たされなければ最後の観測を示して落ちる。"""
    deadline = time.monotonic() + timeout
    last = None
    while time.monotonic() < deadline:
        ok, last = check()
        if ok:
            return
        time.sleep(2)
    raise Failed(f"{timeout} 秒待っても {what}。最後の観測：\n{last}")


# 筋書き ---------------------------------------------------------------------


def confirm_code(t):
    t.expect(r"Write down these 24 words")
    words = t.expect(r"^((?:[a-z]+ ){23}[a-z]+)\s*$").group(1).split()
    # 語を隠してから尋ねる。隠した後の画面に語が残らないことも確かめる
    t.expect(r"Press Enter once you have written them down")
    t.send("")
    t.expect(r"\x1b\[2J.*\x1b\[\?1049l")
    for position in t.expect(r"Enter the words (\d+) and (\d+)").groups():
        t.send(words[int(position) - 1])
    return " ".join(words)


def create_book(a):
    """A：帳簿を作る。24 語の復旧コードのうち 尋ねられた場所の 2 語を答え（9.8.5）、最初の利用者を
    パスキーなしで登録する（10.3。コンテナにはスマートフォンも Bluetooth もない）。復旧コードを返す。"""
    t = a.terminal(
        "init", BOOK, "--name", "e2e", "--entity", "E2E", "--fy-start", "2027-01-01",
        "--office-name", "Head", "--office-address", "Tokyo", "--office-opened-on", "2027-01-01",
    )
    confirm_code(t)
    t.expect(r"Your name, shown as the author")
    t.send("Alice")
    t.expect(r"Register a passkey on your smartphone now\?")
    t.send("n")
    # 最初の利用者登録で復旧コードを使い切り、新しいコードに交代する。
    recovery = confirm_code(t)
    code, out = t.finish()
    if code != 0 or "Created the book." not in out:
        raise Failed(f"A の帳簿を作れない（終了コード {code}）\n{out}")
    users = a.owl("actor", "list", "--book", BOOK)
    if "Alice" not in users:
        raise Failed(f"最初の利用者が登録されていない\n{users}")
    return recovery


def copy_book(a, b):
    """B：A のバックアップを復元して帳簿の複製を持つ（参加の前提。9.10.3）。

    バックアップは書き先のフォルダの中に、日時の付いたフォルダとして作られる（9.14）。
    """
    a.owl("backup", "/root/backups", "--book", BOOK)
    made = a.output("ls", "/root/backups").split()
    if len(made) != 1:
        raise Failed(f"A のバックアップを一つに決められない：{made}")
    archive = subprocess.run(
        ["docker", "exec", a.container, "tar", "-C", "/root/backups", "-cf", "-", made[0]],
        capture_output=True, check=True,
    ).stdout
    subprocess.run(
        ["docker", "exec", "-i", b.container, "sh", "-c", "mkdir -p /root/backups && tar -C /root/backups -xf -"],
        input=archive, check=True,
    )
    b.owl("restore", f"/root/backups/{made[0]}", BOOK)


def pair(a, b, recovery):
    """A が招待し、B が参加する。両側に示される指紋が同じで、A が承認したときだけ登録される（AC-084）。"""
    invite = a.terminal("peer", "invite", "--listen", LISTEN, "--address", a.endpoint,
                        "--role", "bookkeeper", "--book", BOOK)
    invite.expect(r"Enter the recovery code:")
    invite.send(recovery)
    code = invite.expect(r"Invite code \(valid for 15 minutes, single use\): (\S+)").group(1)
    joining = subprocess.Popen(
        ["docker", "exec", b.container, "owl", "peer", "join", code, "--book", BOOK],
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, encoding="utf-8",
    )
    shown_on_a = invite.expect(r"fingerprint (\S+) wants to join").group(1)
    invite.send("y")
    replacement = confirm_code(invite)
    status, invite_out = invite.finish()
    join_out, _ = joining.communicate(timeout=120)
    if status != 0 or "Registered device" not in invite_out:
        raise Failed(f"A が B を登録できない（終了コード {status}）\n{invite_out}\n--- B ---\n{join_out}")
    if joining.returncode != 0 or "Joined the organization" not in join_out:
        raise Failed(f"B が参加できない（終了コード {joining.returncode}）\n{join_out}")
    shown_on_b = re.search(r"This device's fingerprint: ([^.\s]+)", join_out)
    if not shown_on_b or shown_on_b.group(1) != shown_on_a:
        raise Failed(f"両側の指紋が一致しない：A {shown_on_a}、B {shown_on_b and shown_on_b.group(1)}")
    return replacement


def start_sync(peer):
    """アドレスを指定せずに同期を始める（相手は mDNS で見つける。9.10.1）。"""
    out = peer.owl("sync", "start", "--listen", LISTEN, "--book", BOOK)
    if "Started the sync process." not in out:
        raise Failed(f"{peer.service} の同期を始められない\n{out}")


def add_contract(peer, title, ok=True):
    return peer.owl("contract", "add", "--title", title, "--from", "2027-02-01", "--book", BOOK, ok=ok)


def contracts(peer):
    return peer.owl("contract", "list", "--book", BOOK)


def has_contracts(peer, *titles):
    def check():
        listed = contracts(peer)
        return all(t in listed for t in titles), listed
    return check


def discover_and_sync(a, b):
    start_sync(a)
    start_sync(b)
    add_contract(a, "from-a")
    eventually("A の記録が B に届かない", has_contracts(b, "from-a"))
    add_contract(b, "from-b")
    eventually("B の記録が A に届かない", has_contracts(a, "from-a", "from-b"))


def fetch_original(a, b):
    """B が A の保存先にある 1 MiB の原本を取り寄せる。区切りを何度も受け取り、内容が元と一致する（9.11.8）。"""
    a.shell("mkdir -p /root/originals && head -c 1048576 /dev/urandom > /root/invoice.pdf")
    a.owl("storage", "add", "local", "/root/originals", "--book", BOOK)
    a.owl("evidence", "add", "/root/invoice.pdf", "--electronic", "--date", "2027-02-01",
          "--amount", "1100", "--counterparty", "Example", "--book", BOOK)
    storage = a.owl("storage", "list", "--book", BOOK)
    listed = a.owl("evidence", "search", "--amount", "1100", "--book", BOOK)
    found = re.search(r"^([0-9a-f-]{36})", listed, re.M)
    if not found:
        raise Failed(f"A の証憑が見つからない\n{listed}\n{storage}")
    evidence = found.group(1)

    def arrived():
        seen = b.owl("evidence", "search", "--amount", "1100", "--book", BOOK)
        return evidence in seen, seen

    eventually("証憑の記録が B に届かない", arrived)
    b.shell("mkdir -p /root/originals")
    out = b.owl("evidence", "fetch", evidence, "--dial", a.endpoint, "--disk", "/root/originals", "--book", BOOK)
    want = a.output("sha256sum", "/root/invoice.pdf").split()[0]
    got = b.output("sh", "-c", "find /root/originals -type f -exec sha256sum {} +")
    if want not in got:
        raise Failed(f"B に届いた原本が元と一致しない（元 {want}）\n{got}\n{out}\n{storage}")


def partition_and_heal(a, b):
    network = "owl-e2e_lan"
    subprocess.run(["docker", "network", "disconnect", network, b.container], check=True)
    try:
        add_contract(a, "a-while-apart")
        add_contract(b, "b-while-apart")
        time.sleep(5)
        if "a-while-apart" in contracts(b):
            raise Failed("切断中に A の記録が B に届いた（切断できていない）")
    finally:
        subprocess.run(
            ["docker", "network", "connect", "--ip6" if IPV6 else "--ip", b.address, network, b.container],
            check=True,
        )
    eventually("つなぎ直しても B に A の記録が揃わない", has_contracts(b, "a-while-apart", "b-while-apart"))
    eventually("つなぎ直しても A に B の記録が揃わない", has_contracts(a, "a-while-apart", "b-while-apart"))


def revoke(a, b, recovery):
    """A が B を失効させる。失効の後に B が作った記録は、A の正本に入らない（6.22.5、AC-084）。"""
    peers = a.owl("peer", "list", "--book", BOOK)
    others = [line.split()[0] for line in peers.splitlines() if "bookkeeper" in line and "this device" not in line]
    if len(others) != 1:
        raise Failed(f"A の構成員の一覧から B を一つに決められない\n{peers}")
    t = a.terminal("peer", "revoke", others[0], "--reason", "e2e-lost-device", "--book", BOOK)
    t.expect(r"Enter the recovery code:")
    t.send(recovery)
    code, out = t.finish()
    if code != 0:
        raise Failed(f"A が B を失効させられない（終了コード {code}）\n{out}")
    add_contract(b, "after-revocation", ok=False)
    # 失効が B に届いて B が書けなくなるか、書けても A が受け入れないかのどちらか。A の正本に入らないことを確かめる
    time.sleep(20)
    if "after-revocation" in contracts(a):
        raise Failed("失効した B の記録が A の正本に入った")


def logs(peers):
    for peer in peers:
        print(f"--- {peer.service} の同期の状態 ---", file=sys.stderr)
        print(peer.owl("sync", "status", "--book", BOOK, ok=False), file=sys.stderr)


def main():
    # Windows のコンソールでも日本語の報告が化けないようにする
    sys.stdout.reconfigure(encoding="utf-8")
    sys.stderr.reconfigure(encoding="utf-8")
    keep = "--keep" in sys.argv
    a, b = (Peer("a", "fd30::10"), Peer("b", "fd30::11")) if IPV6 else (Peer("a", "172.30.0.10"), Peer("b", "172.30.0.11"))
    subprocess.run([*COMPOSE, "down", "--volumes"], check=False, capture_output=True)
    subprocess.run([*COMPOSE, "up", "-d", "--wait"], check=True)
    steps = [
        ("mDNS での発見と双方向の同期", lambda: discover_and_sync(a, b)),
        ("1 MiB の原本の取得", lambda: fetch_original(a, b)),
        ("切断と再接続", lambda: partition_and_heal(a, b)),
    ]
    try:
        recovery = create_book(a)
        copy_book(a, b)
        recovery = pair(a, b, recovery)
        print("ok  ペアリング")
        steps.append(("失効", lambda: revoke(a, b, recovery)))
        for name, step in steps:
            started = time.monotonic()
            step()
            print(f"ok  {name}（{time.monotonic() - started:.0f} 秒）")
    except Failed as e:
        print(f"FAILED: {e}", file=sys.stderr)
        logs([a, b])
        return 1
    finally:
        if not keep:
            subprocess.run([*COMPOSE, "down", "--volumes"], check=False, capture_output=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
