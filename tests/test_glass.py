#this belongs in tests/test_glass.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - Tests: App Settings glass effects

import os
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import numpy as np
from PyQt6.QtCore import QRectF
from PyQt6.QtGui import QColor, QImage, QPainter
from PyQt6.QtWidgets import QApplication

from apps.utils.depends import appsys_glass as glass

APP = QApplication.instance() or QApplication([])


class GlassTests(unittest.TestCase): #vers 1

    def test_textures_tile_without_seams(self): #vers 1
        """Opposite edges of each tile flow into each other, so no lines show where tiles meet."""
        for name in glass.GLASS_TEXTURES:
            tile = glass.texture_tile(name, 0.6)
            if name in ("None", "Gloss", "Edge glow"):
                self.assertIsNone(tile, name)
                continue
            self.assertEqual((tile.width(), tile.height()), (glass.TILE, glass.TILE), name)
            image = tile.toImage().convertToFormat(QImage.Format.Format_RGBA8888)
            data = np.frombuffer(image.constBits().asstring(image.sizeInBytes()), np.uint8)
            alpha = data.reshape(glass.TILE, glass.TILE, 4)[..., 3].astype(float)
            inside = np.abs(np.diff(alpha, axis=1)).mean()             # step between neighbours inside
            wrap = np.abs(alpha[:, 0] - alpha[:, -1]).mean()           # step across the seam
            self.assertLess(wrap, inside * 2.5 + 3, f"{name} shows a seam")
            self.assertGreater(alpha.max(), 0, f"{name} is empty")

    def test_paint_every_texture(self): #vers 1
        image = QImage(300, 200, QImage.Format.Format_ARGB32_Premultiplied)
        for name in glass.GLASS_TEXTURES:
            image.fill(QColor(20, 30, 60, 120))
            p = QPainter(image)
            glass.paint_glass(p, QRectF(0, 0, 300, 200), name, 0.5)
            p.end()
            changed = image.pixelColor(150, 30) != QColor(20, 30, 60, 120) or name in ("None", "Edge glow")
            self.assertTrue(changed or name in ("Rain", "Reeded"), name)

    def test_kwin_blur_settings(self): #vers 1
        with tempfile.TemporaryDirectory() as folder:
            with mock.patch.dict(os.environ, {"XDG_CONFIG_HOME": folder}):
                self.assertEqual(glass.kwin_blur_settings(), {"enabled": True, "strength": 10, "noise": 5})
                Path(folder, "kwinrc").write_text("[Plugins]\nblurEnabled=false\n\n[Effect-blur]\nBlurStrength=3\n"
                                                  "NoiseStrength=12\n")
                self.assertEqual(glass.kwin_blur_settings(), {"enabled": False, "strength": 3, "noise": 12})


if __name__ == "__main__":
    unittest.main()
