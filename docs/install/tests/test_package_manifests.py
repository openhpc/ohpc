"""Verify the tables included by the guides against the inputs to make manifest."""

import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))

import generate_manifest


class PackageManifests(unittest.TestCase):
    def test_package_tables_are_current(self):
        sources = sorted((HERE.parent / "manifests").glob("*/pkg-ohpc.all"))
        self.assertTrue(sources)
        for source in sources:
            with self.subTest(manifest=source.parent.name):
                table = source.with_suffix(".md.j2")
                self.assertEqual(
                    table.read_text(encoding="utf-8"),
                    generate_manifest.generate_pkg_md(source),
                    f"Run 'make manifest' in docs/install to refresh {table.name}",
                )


if __name__ == "__main__":
    unittest.main()
