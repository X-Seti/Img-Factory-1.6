#this belongs in tests/test_theme_exchange.py - Version: 1
# X-Seti - December16 2026 - IMG Factory 1.6 - Tests: App Settings theme import and export

import json
import tempfile
import unittest
from pathlib import Path

from apps.utils.depends.appsys_theme_read import (
    css_color, guess_engine, parts_from_theme, read_gtk, read_theme, theme_from_parts)
from apps.utils.depends.appsys_theme_write import TARGETS, write_theme

ROOT = Path(__file__).resolve().parents[1]


class ThemeExchangeTests(unittest.TestCase): #vers 1

    def setUp(self): #vers 1
        self._dir = tempfile.TemporaryDirectory()
        self.dir = Path(self._dir.name)

    def tearDown(self): #vers 1
        self._dir.cleanup()

    def test_every_export_reads_back(self): #vers 1
        theme = json.loads((ROOT / "apps/themes/gta_forums_dark.json").read_text(encoding="utf-8"))
        want = parts_from_theme(theme)
        for target in TARGETS:
            engine, path = guess_engine(write_theme(target, theme, self.dir / target))
            got = read_theme(engine, path, want)
            keys = ("title", "title_text") if target in ("metacity", "xfwm4") else (
                "window", "window_text", "base", "text", "button", "highlight", "highlight_text")
            self.assertEqual({k: got.get(k) for k in keys}, {k: want[k] for k in keys}, target)

    def test_export_never_overwrites(self): #vers 1
        theme = {"name": "One", "colors": {"bg_primary": "#101010", "text_primary": "#eeeeee"}}
        folders = {target: self.dir / Path(TARGETS[target][1]) for target in TARGETS}   # GTK and borders share one
        for target, folder in folders.items():
            write_theme(target, theme, folder)
        for target, folder in folders.items():
            self.assertRaises(FileExistsError, write_theme, target, theme, folder)

    def test_gtk_colours(self): #vers 1
        names = {"bg": "#202020", "fg": "rgba(255, 255, 255, 0.5)"}
        self.assertEqual(css_color("@bg", names), "#202020")
        self.assertEqual(css_color("@fg", names, "#000000"), "#808080")
        self.assertEqual(css_color("mix(#000, #fff, 0.5)", names), "#808080")
        self.assertEqual(css_color("@missing", names), "")
        self.assertEqual(css_color("@loop", {"loop": "@loop"}), "")

    def test_gtk2_colour_scheme(self): #vers 1
        (self.dir / "Old/gtk-2.0").mkdir(parents=True)
        (self.dir / "Old/gtk-2.0/gtkrc").write_text(
            'gtk-color-scheme = "bg_color:#3b3b3e\\nbase_color:white\\nfg_color:#eee"\n')
        parts = read_gtk(self.dir / "Old")
        self.assertEqual((parts["window"], parts["base"], parts["window_text"]), ("#3b3b3e", "#ffffff", "#eeeeee"))

    def test_border_theme_keeps_the_rest(self): #vers 1
        under = {"name": "Mine", "colors": {"bg_primary": "#123456"}}
        theme = theme_from_parts({"name": "Edge", "title": "#000000"}, "xfwm4", under)
        self.assertEqual(theme["colors"]["bg_primary"], "#123456")
        self.assertEqual(theme["colors"]["titlebar_text"], "#ffffff")
        self.assertNotIn("titlebar_bg", under["colors"])


if __name__ == "__main__":
    unittest.main()
