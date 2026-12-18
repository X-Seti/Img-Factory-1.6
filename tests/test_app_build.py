#this belongs in tests/test_app_build.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - Tests: App Settings build number follows its file version

import re
import unittest
from pathlib import Path

SOURCE = Path(__file__).resolve().parents[1] / "apps/utils/app_settings_system.py"


class AppBuildTests(unittest.TestCase): #vers 1

    def test_build_number_matches_file_version(self): #vers 1
        text = SOURCE.read_text(encoding="utf-8")
        header = re.search(r"Version: (\d+)", text[:400]).group(1)
        number = re.search(r"(?m)^App_file_version = (\d+)", text).group(1)
        self.assertEqual(number, header, "App_file_version must match the Version: N at the top of the file")


if __name__ == "__main__":
    unittest.main()
