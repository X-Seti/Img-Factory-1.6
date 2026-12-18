#this belongs in tests/test_app_build.py - Version: 2
# X-Seti - December18 2026 - IMG Factory 1.6 - Tests: every tool's build number follows its file version

import re
import unittest
from pathlib import Path

APPS = Path(__file__).resolve().parents[1] / "apps"


def _version(path) -> str:
    return re.search(r"Version: (\d+)", path.read_text(encoding="utf-8")[:400]).group(1)


class AppBuildTests(unittest.TestCase): #vers 2

    def test_build_numbers_match_file_versions(self): #vers 2
        """App_file_version = N must match the Version: N of its own file, or of App_version_file."""
        found = 0
        for path in sorted(APPS.rglob("*.py")):
            if "__pycache__" in path.parts:
                continue
            text = path.read_text(encoding="utf-8", errors="replace")
            number = re.search(r"(?m)^\s*App_file_version\s*=\s*(\d+)", text)
            if not number:
                continue
            found += 1
            other = re.search(r'(?m)^\s*App_version_file\s*=\s*"([^"]+)"', text)
            source = APPS / other.group(1) if other else path
            with self.subTest(tool=str(path.relative_to(APPS))):
                self.assertTrue(source.is_file(), f"{source} not found")
                self.assertEqual(number.group(1), _version(source),
                                 f"App_file_version must match Version: N of {source.relative_to(APPS)}")
        self.assertGreaterEqual(found, 20, "tools with a build number")


if __name__ == "__main__":
    unittest.main()
