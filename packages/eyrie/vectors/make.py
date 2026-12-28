"""形式の見本を、設計書 2 章の文章だけから作る。

Haskell の書き手とは別の実装である。両方が同じバイト列を作ることで、設計書と実装の食い違いに気付ける。
標準ライブラリだけを使う。試験の見本を作るためのもので、本物の鍵には使わない（処理時間が鍵によって変わる）。

使い方：python3 vectors/make.py > vectors/format-1.txt
"""

import hashlib
import hmac
import json
import struct


def sha256(purpose, *parts):
    return hashlib.sha256(purpose + b"\0" + b"".join(parts)).digest()


def hkdf(key, salt, info, size):
    secret = hmac.new(salt, key, hashlib.sha256).digest()
    return hmac.new(secret, info + b"\x01", hashlib.sha256).digest()[:size]


# --- XChaCha20-Poly1305 ---


def rotate(x, n):
    return ((x << n) | (x >> (32 - n))) & 0xFFFFFFFF


def rounds(words):
    x = list(words)

    def quarter(a, b, c, d):
        for p, q, r, n in ((a, b, d, 16), (c, d, b, 12), (a, b, d, 8), (c, d, b, 7)):
            x[p] = (x[p] + x[q]) & 0xFFFFFFFF
            x[r] = rotate(x[r] ^ x[p], n)

    for _ in range(10):
        for step in ((0, 4, 8, 12), (1, 5, 9, 13), (2, 6, 10, 14), (3, 7, 11, 15)):
            quarter(*step)
        for step in ((0, 5, 10, 15), (1, 6, 11, 12), (2, 7, 8, 13), (3, 4, 9, 14)):
            quarter(*step)
    return x


CONSTANTS = struct.unpack("<4I", b"expand 32-byte k")


def block(key, counter, nonce):
    start = [*CONSTANTS, *struct.unpack("<8I", key), counter, *struct.unpack("<3I", nonce)]
    return struct.pack("<16I", *((a + b) & 0xFFFFFFFF for a, b in zip(start, rounds(start))))


def subkey(key, nonce16):
    x = rounds([*CONSTANTS, *struct.unpack("<8I", key), *struct.unpack("<4I", nonce16)])
    return struct.pack("<8I", *x[:4], *x[12:])


def poly1305(key, message):
    r = int.from_bytes(key[:16], "little") & 0x0FFFFFFC0FFFFFFC0FFFFFFC0FFFFFFF
    total = 0
    for i in range(0, len(message), 16):
        total = (total + int.from_bytes(message[i : i + 16] + b"\x01", "little")) * r % (2**130 - 5)
    return ((total + int.from_bytes(key[16:], "little")) % 2**128).to_bytes(16, "little")


def encrypt(key, nonce, header, content):
    key, nonce = subkey(key, nonce[:16]), bytes(4) + nonce[16:]
    stream = b"".join(block(key, 1 + i, nonce) for i in range((len(content) + 63) // 64))
    sealed = bytes(a ^ b for a, b in zip(content, stream))

    def filled(part):
        return part + bytes(-len(part) % 16)

    sizes = struct.pack("<QQ", len(header), len(sealed))
    return sealed + poly1305(block(key, 0, nonce)[:32], filled(header) + filled(sealed) + sizes)


# --- 封筒 ---


def padded(content):
    marked = content + b"\x80"
    size = len(marked)
    exponent = size.bit_length() - 1
    step = 1 << (exponent - exponent.bit_length())
    return marked + bytes(-size % step)


def envelope(purpose, name, content, nonce):
    header = b"eyrie\x01\x01\x01" + RECORD + name + hkdf(KEY, RECORD, b"eyrie/key-name/1", 16) + nonce
    return header + encrypt(hkdf(KEY, RECORD, purpose, 32), nonce, header, padded(content))


def measured(part):
    return struct.pack(">I", len(part)) + part


# --- 本文 ---


def canonical(value):
    """欄の名前は ASCII なので、json の並べ方が正規形と一致する。"""
    return json.dumps(value, ensure_ascii=False, sort_keys=True, separators=(",", ":")).encode()


def digest(raw):
    return {"alg": "sha256/commit/1", "value": raw.hex()}


def reference(raw, name):
    return {"digest": digest(raw), "name": name.hex()}


def redactable(salt, value):
    hashed = sha256(b"eyrie/redactable/1", salt, canonical(value))
    return {"$hash": {"alg": "sha256/redactable/1", "value": hashed.hex()}}


def sign(purpose, method, raw, key=b"author"):
    """見本の署名。方式の名前は sample/1 で、中身は決まった計算にすぎない。"""
    message = b"\0".join([purpose, b"sample/1", method, raw])
    return {"scheme": "sample/1", "value": sha256(b"sample-signature", key, message).hex()}


def commit(title, name, fields, values, nonce, signers=(b"author",)):
    body = canonical({"digest": "sha256/commit/1", "name": name.hex(), "record": RECORD.hex(), **fields})
    raw = sha256(b"eyrie/commit/1", body)
    signatures = [sign(b"eyrie/commit-signature/1", b"sha256/commit/1", raw, key) for key in signers]
    closing = canonical({"signatures": signatures, "values": values})
    sealed = envelope(b"eyrie/commit/1", name, measured(body) + measured(closing), nonce)
    show(title + ".body", body.hex())
    show(title + ".identity", raw.hex())
    show(title + ".closing", closing.hex())
    show(title + ".envelope", sealed.hex())
    return raw, sealed


def packed(envelopes):
    return b"eyriepak\x01" + struct.pack(">I", len(envelopes)) + b"".join(map(measured, envelopes))


def show(title, value):
    print(title, "=", value)


RECORD = bytes(range(16))
KEY = bytes(range(32, 64))
SECRET = bytes(range(64, 96))


def name(n):
    return bytes(15) + bytes([n])


def salt(n):
    return bytes(31) + bytes([n])


def nonce(n):
    return bytes(range(100, 123)) + bytes([n])


def event(kind, version, value):
    return {"type": kind, "value": value, "version": version}


def main():
    print("# vectors/make.py が作った。手で直さない。")
    show("key-name", hkdf(KEY, RECORD, b"eyrie/key-name/1", 16).hex())
    text = "引用符\" 逆斜線\\ 改行\n 制御\x01\x1f\x7f 絵文字😀"
    root, first = commit(
        "root",
        name(1),
        {
            "kind": "root",
            "author": {"self": 0},
            "events": [event("Opened", 1, {"b": [None, True, False, -7], "a": text, "B-1": {}})],
            "meta": {"at": "2026-12-26"},
            "secret": SECRET.hex(),
        },
        [],
        nonce(1),
    )
    author = {"commit": reference(root, name(1)), "event": 0}
    customer = {"name": "取引先", "limit": 2**53 - 1}
    left, second = commit(
        "events",
        name(2),
        {
            "kind": "events",
            "author": author,
            "cosigners": [{"commit": reference(root, name(1)), "event": 1}, {"self": 1}],
            "events": [
                event("Named", 2, redactable(salt(1), customer)),
                event("Noted", 1, [redactable(salt(2), "消した値")]),
            ],
            "meta": redactable(salt(3), None),
            "parents": [reference(root, name(1))],
        },
        [[salt(1).hex(), customer], None, [salt(3).hex(), None]],
        nonce(2),
        signers=(b"author", b"cosigner", b"newcomer"),
    )
    right, third = commit(
        "other",
        name(3),
        {
            "kind": "events",
            "author": author,
            "cosigners": [],
            "events": [event("Noted", 1, "x" * 300)],
            "meta": None,
            "parents": [reference(root, name(1))],
        },
        [],
        nonce(3),
    )
    heads = sorted([(left, name(2)), (right, name(3))])
    parents = [reference(*head) for head in heads]
    joined = b"".join(b"sha256/commit/1\0" + raw for raw, _ in heads)
    merged = hmac.new(SECRET, b"eyrie/merge/1\0" + joined, hashlib.sha256).digest()[:16]
    show("merge.name", merged.hex())
    _, fourth = commit(
        "merge", merged, {"kind": "merge", "parents": parents, "rule": "eyrie/merge/1"}, [], nonce(4), signers=()
    )
    _, fifth = commit(
        "resolution",
        name(5),
        {
            "kind": "resolution",
            "author": author,
            "cosigners": [],
            "drops": [reference(right, name(3))],
            "meta": None,
            "parents": parents,
            "reason": redactable(salt(4), "二重に入れた"),
        },
        [[salt(4).hex(), "二重に入れた"]],
        nonce(5),
    )
    witness = canonical(
        {
            "author": author,
            "count": 3,
            "digest": "sha256/witness/1",
            "heads": parents,
            "number": 2,
            "previous": sha256(b"eyrie/witness/1", b"before").hex(),
            "record": RECORD.hex(),
        }
    )
    raw = sha256(b"eyrie/witness/1", witness)
    closing = canonical({"signature": sign(b"eyrie/witness-signature/1", b"sha256/witness/1", raw)})
    writer = b"eyrie/witness/1\0sha256/commit/1\0" + root + struct.pack(">Q", 0)
    named = hmac.new(SECRET, writer, hashlib.sha256).digest()[:16]
    show("witness.body", witness.hex())
    show("witness.envelope", envelope(b"eyrie/witness/1", named, measured(witness) + measured(closing), nonce(6)).hex())
    show("pack", packed([first, second, third, fourth, fifth]).hex())


if __name__ == "__main__":
    main()
