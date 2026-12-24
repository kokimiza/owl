#!/bin/sh
# 端末のコンテナの起動：D-Bus のセッションと gnome-keyring（Secret Service）を動かしてから待つ。
# 鍵は owl が OS の資格情報ストアに置くため（cbits/keystore.c）。結合テストは docker exec で owl を動かす。
set -eu
mkdir -p /root/.local/share/keyrings
dbus-daemon --session --address="$DBUS_SESSION_BUS_ADDRESS" --fork --nopidfile
# テスト用の使い捨ての鍵束。パスワードは標準入力で渡し、コンテナの外に出さない
printf 'e2e' | gnome-keyring-daemon --unlock --components=secrets >/dev/null
# 準備の確認で org.freedesktop.secrets に直接話しかけない。名前の持ち主がまだいないと D-Bus が
# 二つ目のデーモンを自動起動し、そちらが名前を取ると鍵束がロックされたままになる。
# バスに名前の持ち主を尋ね（自動起動しない）、既定の鍵束が開いていることまで確かめる
until dbus-send --session --print-reply --dest=org.freedesktop.DBus /org/freedesktop/DBus \
        org.freedesktop.DBus.NameHasOwner string:org.freedesktop.secrets 2>/dev/null | grep -q 'boolean true'; do
    sleep 0.2
done
until dbus-send --session --print-reply --dest=org.freedesktop.secrets \
        /org/freedesktop/secrets/collection/login org.freedesktop.DBus.Properties.Get \
        string:org.freedesktop.Secret.Collection string:Locked 2>/dev/null | grep -q 'boolean false'; do
    sleep 0.2
done
touch /run/owl-ready
exec sleep infinity
