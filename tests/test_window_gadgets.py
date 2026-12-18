#this belongs in tests/test_window_gadgets.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - Tests: App Settings window gadgets

import os
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from apps.utils.depends import appsys_gadgets as gadgets

RC = """[General]
ActiveTextColor=230,230,230
InactiveTextColor=120,120,120

[Layout]
TitleHeight=16
ButtonWidth=14
ButtonWidthClose=30
ButtonHeight=14
ButtonSpacing=4
TitleEdgeRight=6
"""


class WindowGadgetsTests(unittest.TestCase): #vers 1

    def setUp(self): #vers 1
        self._dir = tempfile.TemporaryDirectory()
        self.dir = Path(self._dir.name)
        self._env = mock.patch.dict(os.environ, {"XDG_DATA_HOME": str(self.dir / "share")})
        self._env.start()
        self.theme = gadgets.aurorae_folders()[0] / "Sample"
        self.theme.mkdir(parents=True)
        (self.theme / "Samplerc").write_text(RC, encoding="utf-8")
        (self.theme / "decoration.svg").write_text("<svg xmlns='http://www.w3.org/2000/svg'/>", encoding="utf-8")
        (self.theme / "metadata.desktop").write_text("[Desktop Entry]\nName=Sample\nX-KDE-PluginInfo-Name=Sample\n")
        for button in ("close", "minimize", "maximize"):
            (self.theme / f"{button}.svg").write_text(gadgets.style_svg("Flat", button, 14), encoding="utf-8")

    def tearDown(self): #vers 1
        self._env.stop()
        self._dir.cleanup()

    def test_styles_have_every_state(self): #vers 1
        for style in gadgets.STYLES:
            for button in gadgets.BUTTONS:
                svg = gadgets.style_svg(style, button, 18, "#ffffff")
                for state in gadgets.STATES:
                    self.assertIn(f'id="{state}-center"', svg, f"{style} {button} {state}")

    def test_swap_builtin_style(self): #vers 1
        out = gadgets.swap_gadgets(self.theme, "Plastik", "Sample-Plastik", tune={"ButtonSpacing": 7})
        theme = gadgets.read_aurorae(out)
        self.assertEqual(theme["name"], "Sample-Plastik")
        self.assertEqual((theme["button_width"], theme["button_height"], theme["button_spacing"]), (16, 16, 7))
        self.assertEqual(theme["widths"], {})              # old close width gone
        self.assertEqual(set(gadgets.gadget_files(out)), set(gadgets.BUTTONS))
        self.assertIn("Name=Sample-Plastik", (out / "metadata.desktop").read_text())
        self.assertEqual(gadgets.read_aurorae(self.theme)["button_width"], 14)   # original untouched

    def test_take_export_and_import_back(self): #vers 1
        name = gadgets.import_aurorae(self.theme)
        self.assertEqual(gadgets.set_info(name)["widths"]["close"], 30)
        pack = gadgets.export_set(name, self.dir / "sample")
        gadgets.delete_set(name)
        self.assertNotIn(name, [s["name"] for s in gadgets.list_sets()])
        self.assertEqual(gadgets.import_gadgets(pack), name)
        out = gadgets.swap_gadgets(self.theme, name, "Sample-Again")
        self.assertEqual(gadgets.read_aurorae(out)["widths"]["close"], 30)

    def test_never_replaces_itself(self): #vers 1
        with self.assertRaises(ValueError):
            gadgets.swap_gadgets(self.theme, "Flat", "Sample")


if __name__ == "__main__":
    unittest.main()
