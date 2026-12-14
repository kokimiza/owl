"""Git のない PATH で、owl のすべてのテストを実行する（設計書 13.13、AC-091）。

使い方：python ci/without_git.py          先に just build でビルドしておく
PATH に残すのは、テストが起動する owl と whoami だけ。
"""

import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).parent.parent


def built(target):
    return Path(subprocess.run(["cabal", "list-bin", target], cwd=ROOT, check=True, capture_output=True, text=True).stdout.strip())


def main():
    tests, owl = built("owl-test"), built("exe:owl")
    with tempfile.TemporaryDirectory() as tools:
        if os.name == "nt":
            system = str(Path(os.environ["SystemRoot"]) / "System32")
        else:
            system = tools
            os.symlink(shutil.which("whoami"), Path(tools) / "whoami")
        path = os.pathsep.join([str(owl.parent), system])
        if shutil.which("git", path=path):
            sys.exit(f"Git が PATH に残っている：{path}")
        env = {**os.environ, "PATH": path, "owl_datadir": str(ROOT)}
        sys.exit(subprocess.run([str(tests)], cwd=ROOT, env=env).returncode)


main()
