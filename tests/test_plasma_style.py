#this belongs in tests/test_plasma_style.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - Tests: App Settings Plasma styles

import json
import os
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from PyQt6.QtCore import QByteArray
from PyQt6.QtSvg import QSvgRenderer
from PyQt6.QtWidgets import QApplication

from apps.utils.depends import appsys_plasma_style as plasma
from apps.utils.depends.appsys_theme_read import parts_from_theme
from apps.utils.depends.appsys_theme_write import write_theme

ROOT = Path(__file__).resolve().parents[1]
APP = QApplication.instance() or QApplication([])
PIECES = ("topleft", "top", "topright", "left", "center", "right", "bottomleft", "bottom", "bottomright")


class PlasmaStyleTests(unittest.TestCase): #vers 1

    def setUp(self): #vers 1
        self._dir = tempfile.TemporaryDirectory()
        self.dir = Path(self._dir.name)
        self._env = mock.patch.dict(os.environ, {"XDG_DATA_HOME": str(self.dir / "share")})
        self._env.start()
        self.theme = json.loads((ROOT / "apps/themes/gta_forums_dark.json").read_text(encoding="utf-8"))

    def tearDown(self): #vers 1
        self._env.stop()
        self._dir.cleanup()

    def test_frame_pieces_exact(self): #vers 1
        """Every piece is there and exactly its size, or Plasma stretches it and shows seams."""
        for radius in (0, 6, 14):
            svg = QSvgRenderer(QByteArray(plasma.frame_svg("#202020", "#ffffff", 0.8, radius, 1, 0.3, 10, 8).encode()))
            k = max(radius, 2)
            for prefix in ("", "mask-"):
                for piece in PIECES:
                    self.assertTrue(svg.elementExists(prefix + piece), prefix + piece)
                    size = svg.boundsOnElement(prefix + piece).size()
                    self.assertEqual((round(size.width(), 3), round(size.height(), 3)), (k, k), f"{radius} {prefix}{piece}")
            for side in ("top", "bottom", "left", "right"):
                self.assertTrue(svg.elementExists(f"hint-{side}-margin"))
                self.assertTrue(svg.elementExists(f"shadow-hint-{side}-margin"))

    def test_write_and_read_back(self): #vers 1
        self.theme["plasma_style"] = {"radius": 11, "panel_opacity": 0.6, "blur": False, "panel_color": "Accent"}
        folder = write_theme("plasma", self.theme, plasma.plasma_folders()[0])
        for variant in ("", "translucent/", "solid/", "opaque/"):
            for name in ("widgets/panel-background", "dialogs/background", "widgets/background", "widgets/tooltip"):
                self.assertTrue(QSvgRenderer(str(folder / f"{variant}{name}.svg")).isValid(), variant + name)
        found = plasma.read_plasma_style(folder)
        self.assertEqual({k: found["options"][k] for k in ("radius", "panel_opacity", "blur", "panel_color")},
                         {"radius": 11, "panel_opacity": 0.6, "blur": False, "panel_color": "Accent"})
        self.assertEqual(found["parts"]["window"], parts_from_theme(self.theme)["window"])
        self.assertIn("intensity=0.55", (folder / "plasmarc").read_text())      # dark theme darkens behind
        self.assertIn(folder.name, [name for name, _f in plasma.find_plasma_styles()])

    def test_read_other_style(self): #vers 1
        """A style made elsewhere: see-through and corners measured from its pictures."""
        folder = plasma.plasma_folders()[0] / "Other"
        (folder / "widgets").mkdir(parents=True)
        (folder / "metadata.json").write_text(json.dumps({"KPlugin": {"Id": "Other", "Name": "Other"}}))
        (folder / "plasmarc").write_text("[BlurBehindEffect]\nenabled=false\n")
        (folder / "widgets/panel-background.svg").write_text(
            plasma.frame_svg("#336699", "#ffffff", 0.5, 0, 1, 0.3, 0, 3), encoding="utf-8")
        found = plasma.read_plasma_style(folder)
        self.assertIsNone(found["parts"])                  # no colors file: follows the colour scheme
        self.assertFalse(found["options"]["blur"])
        self.assertAlmostEqual(found["options"]["panel_opacity"], 0.5, delta=0.02)


if __name__ == "__main__":
    unittest.main()
