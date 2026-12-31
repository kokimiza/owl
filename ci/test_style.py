"""検査器が見逃しやすい依存と除外の境界を確かめる。"""

from pathlib import Path
from tempfile import TemporaryDirectory
from unittest import TestCase, main
from unittest.mock import patch

import style


class StyleTests(TestCase):
    def test_cycle_and_indirect_import(self):
        graph = {
            "Application.Command.Post": ["Application.Port.Resolve"],
            "Application.Port.Resolve": ["Shared"],
            "Shared": ["Application.Port.Resolve", "Query.Traceability"],
        }
        self.assertEqual(list(style.dependencies(graph)), [
            "層の依存違反 Application.Command.Post → Application.Port.Resolve → Shared → Query.Traceability"
        ])

    def test_open_book_boundary(self):
        graph = {
            "Interface.Cli": ["Infrastructure.OpenBook", "Helper"],
            "Infrastructure.OpenBook": ["Infrastructure.Engine"],
            "Helper": ["Infrastructure.Store.Tx"],
        }
        self.assertEqual(list(style.dependencies(graph)), [
            "層の依存違反 Interface.Cli → Helper → Infrastructure.Store.Tx"
        ])

    def test_package_bench_and_generated_copy(self):
        with TemporaryDirectory() as root, patch.object(style, "ROOTS", [root]):
            package = Path(root, "new-library")
            bench = package / "bench" / "Main.hs"
            copy = package / "dist-newstyle" / "Main.hs"
            for path in (bench, copy):
                path.parent.mkdir(parents=True)
                path.write_text("import\n  Crypto.Hash qualified as Hash\n", encoding="utf-8")
            self.assertEqual(list(style.sources()), [bench])
            self.assertIn("crypton", style.check(bench)[0])

    def test_package_import_from_pure_layer(self):
        with TemporaryDirectory() as root:
            domain = Path(root, "Book.hs")
            helper = Path(root, "Helper.hs")
            domain.write_text('module Domain.Book where\nimport "pkg" Helper\n', encoding="utf-8")
            helper.write_text("module Helper where\n-- import Database.X\nimport System.IO\n", encoding="utf-8")
            self.assertEqual(style.check_dependencies([domain, helper]), [
                "層の依存違反 Domain.Book → Helper → System.IO"
            ])


if __name__ == "__main__":
    main()
