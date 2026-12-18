#this belongs in apps/utils/depends/appsys_glass_func.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - App Settings glass controls

"""
Glass group on the Panels tab: texture and strength for see-through windows, blur behind,
KWin's blur and noise strength, and a preview over a busy background.
"""

##class AppsysGlassMixin: -
# _apply_kwin_blur
# _create_glass_group
# _glass_changed
# _load_glass_controls

##class GlassPreview: -
# _background
# __init__
# paintEvent
# set_look
# sizeHint

import subprocess

from PyQt6.QtCore import QPointF, QRectF, QSize, Qt
from PyQt6.QtGui import QColor, QFont, QImage, QLinearGradient, QPainter, QRadialGradient
from PyQt6.QtWidgets import (
    QCheckBox, QComboBox, QGridLayout, QGroupBox, QLabel, QPushButton, QSlider, QWidget)

from apps.utils.depends import appsys_glass as glass


class GlassPreview(QWidget): #vers 1
    """A busy background, blurred as KWin would, under the window tint and the glass texture."""

    def __init__(self, parent=None): #vers 1
        super().__init__(parent)
        self.setMinimumHeight(140)
        self._look = {}
        self._back = None

    def sizeHint(self): #vers 1
        return QSize(420, 150)

    def _background(self) -> QImage: #vers 1
        if self._back is None or self._back.size() != self.size():
            image = QImage(self.size(), QImage.Format.Format_RGB32)
            p = QPainter(image)
            sky = QLinearGradient(0, 0, self.width(), self.height())
            sky.setColorAt(0, QColor("#1d3557"))
            sky.setColorAt(1, QColor("#e76f51"))
            p.fillRect(image.rect(), sky)
            for x, y, r, c in ((0.2, 0.8, 70, "#f4a261"), (0.6, 0.3, 60, "#2a9d8f"), (0.9, 0.7, 50, "#e9c46a"),
                               (0.4, 0.4, 35, "#ffffff")):
                glow = QRadialGradient(QPointF(x * self.width(), y * self.height()), r)
                glow.setColorAt(0, QColor(c))
                glow.setColorAt(1, QColor(0, 0, 0, 0))
                p.fillRect(image.rect(), glow)
            p.setPen(QColor("#ffffff"))
            p.setFont(QFont(self.font().family(), 13, QFont.Weight.Bold))
            for row in range(0, self.height(), 26):         # text behind, to see the blur
                p.drawText(8, row + 18, "Text behind the window  " * 4)
            p.end()
            self._back = image
        return self._back

    def set_look(self, look): #vers 1
        """look: texture, strength 0-100, blur on, KWin strength 1-15, noise 0-14, tint colour, opacity 0-100."""
        self._look = look
        self.update()

    def paintEvent(self, _event): #vers 1
        o = self._look
        if not o:
            return
        p = QPainter(self)
        back = self._background()
        if o["blur"]:                                    # KWin's blur: softer with strength
            scale = max(2, int(o["kwin_strength"]) * 2)
            small = back.scaled(max(1, back.width() // scale), max(1, back.height() // scale),
                                Qt.AspectRatioMode.IgnoreAspectRatio, Qt.TransformationMode.SmoothTransformation)
            back = small.scaled(back.size(), Qt.AspectRatioMode.IgnoreAspectRatio,
                                Qt.TransformationMode.SmoothTransformation)
        p.drawImage(0, 0, back)
        r = QRectF(self.rect())
        if o["blur"] and o["kwin_noise"]:                # KWin's noise sits on the blur
            glass.paint_glass(p, r, "Frosted", o["kwin_noise"] / 40)
        tint = QColor(o["tint"])
        tint.setAlphaF(o["opacity"] / 100)
        p.fillRect(r, tint)
        glass.paint_glass(p, r, o["texture"], o["strength"] / 100)
        p.setPen(QColor(o["text"]))
        p.setFont(QFont(self.font().family(), 10))
        p.drawText(r.adjusted(10, 0, -10, -8), Qt.AlignmentFlag.AlignBottom,
                   f"{o['texture']} glass - window opacity {o['opacity']}%")
        p.end()


class AppsysGlassMixin: #vers 1
    """Glass controls for the settings dialog."""

    def _create_glass_group(self) -> QGroupBox: #vers 1
        cs = self.app_settings.current_settings
        box = QGroupBox("Glass (see-through windows)")
        box.setAutoFillBackground(True)
        grid = QGridLayout(box)
        grid.setColumnStretch(1, 1)
        self._glass_texture_combo = QComboBox()
        for name in glass.GLASS_TEXTURES:
            self._glass_texture_combo.addItem(name)
            self._glass_texture_combo.setItemData(self._glass_texture_combo.count() - 1, glass.GLASS_TIPS[name],
                                                  Qt.ItemDataRole.ToolTipRole)
        grid.addWidget(QLabel("Texture:"), 0, 0)
        grid.addWidget(self._glass_texture_combo, 0, 1, 1, 2)
        self._glass_strength = QSlider(Qt.Orientation.Horizontal)
        self._glass_strength.setRange(0, 100)
        self._glass_strength_lbl = QLabel()
        self._glass_strength_lbl.setFixedWidth(40)
        grid.addWidget(QLabel("Strength:"), 1, 0)
        grid.addWidget(self._glass_strength, 1, 1)
        grid.addWidget(self._glass_strength_lbl, 1, 2)
        self._glass_blur_chk = QCheckBox("Blur the desktop behind see-through windows")
        grid.addWidget(self._glass_blur_chk, 2, 0, 1, 3)
        self._glass_blur_note = QLabel(glass.blur_status())
        self._glass_blur_note.setWordWrap(True)
        self._glass_blur_note.setTextInteractionFlags(Qt.TextInteractionFlag.TextSelectableByMouse)
        grid.addWidget(self._glass_blur_note, 3, 0, 1, 3)

        kwin = glass.kwin_blur_settings()
        kbox = QGroupBox("KWin blur (all of Plasma)")
        kbox.setToolTip("Panels, menus, Kvantum windows and window borders share these")
        kgrid = QGridLayout(kbox)
        kgrid.setColumnStretch(1, 1)
        self._kwin_blur_on = QCheckBox("Blur effect on")
        self._kwin_blur_on.setChecked(kwin["enabled"])
        kgrid.addWidget(self._kwin_blur_on, 0, 0, 1, 3)
        self._kwin_blur_strength = QSlider(Qt.Orientation.Horizontal)
        self._kwin_blur_strength.setRange(1, 15)
        self._kwin_blur_strength.setValue(kwin["strength"])
        self._kwin_noise = QSlider(Qt.Orientation.Horizontal)
        self._kwin_noise.setRange(0, 14)
        self._kwin_noise.setValue(kwin["noise"])
        self._kwin_noise.setToolTip("Grain on the blur; turned up it looks smudged")
        for row, (text, slider) in enumerate((("Blur strength:", self._kwin_blur_strength),
                                              ("Noise strength:", self._kwin_noise)), 1):
            kgrid.addWidget(QLabel(text), row, 0)
            kgrid.addWidget(slider, row, 1)
            value = QLabel(str(slider.value()))
            value.setFixedWidth(40)
            slider.valueChanged.connect(lambda v, l=value: l.setText(str(v)))
            kgrid.addWidget(value, row, 2)
        apply = QPushButton("Apply to KWin")
        apply.setToolTip("Write these to KWin and reload its blur effect")
        apply.clicked.connect(self._apply_kwin_blur)
        kgrid.addWidget(apply, 3, 0)
        self._kwin_blur_status = QLabel("")
        self._kwin_blur_status.setWordWrap(True)
        kgrid.addWidget(self._kwin_blur_status, 3, 1, 1, 2)
        grid.addWidget(kbox, 4, 0, 1, 3)

        self._glass_preview = GlassPreview()
        grid.addWidget(self._glass_preview, 5, 0, 1, 3)

        self._glass_texture_combo.currentTextChanged.connect(self._glass_changed)
        self._glass_strength.valueChanged.connect(self._glass_changed)
        self._glass_blur_chk.toggled.connect(self._glass_changed)
        for widget in (self._kwin_blur_on, self._kwin_blur_strength, self._kwin_noise):
            signal = widget.toggled if isinstance(widget, QCheckBox) else widget.valueChanged
            signal.connect(self._glass_changed)
        panel_slider = getattr(self, "_panel_opacity_slider", None)
        if panel_slider is not None:
            panel_slider.valueChanged.connect(self._glass_changed)
        self._load_glass_controls()
        return box

    def _load_glass_controls(self): #vers 1
        """Show the current glass settings."""
        cs = self.app_settings.current_settings
        controls = (self._glass_texture_combo, self._glass_strength, self._glass_blur_chk)
        for control in controls:
            control.blockSignals(True)
        name = cs.get("glass_texture", "None")
        self._glass_texture_combo.setCurrentText(name if name in glass.GLASS_TEXTURES else "None")
        self._glass_strength.setValue(int(cs.get("glass_strength", 40)))
        self._glass_blur_chk.setChecked(bool(cs.get("glass_blur", True)))
        for control in controls:
            control.blockSignals(False)
        self._glass_changed()

    def _glass_changed(self, *_args): #vers 1
        cs = self.app_settings.current_settings
        cs["glass_texture"] = self._glass_texture_combo.currentText()
        cs["glass_strength"] = self._glass_strength.value()
        cs["glass_blur"] = self._glass_blur_chk.isChecked()
        self._glass_strength_lbl.setText(f"{self._glass_strength.value()}%")
        colors = self.app_settings.get_theme_colors() or {}
        self._glass_preview.set_look({
            "texture": cs["glass_texture"], "strength": cs["glass_strength"],
            "blur": cs["glass_blur"] and self._kwin_blur_on.isChecked(),
            "kwin_strength": self._kwin_blur_strength.value(), "kwin_noise": self._kwin_noise.value(),
            "tint": colors.get("bg_primary", "#1a1a2e"), "text": colors.get("text_primary", "#ffffff"),
            "opacity": int(cs.get("panel_opacity", 100))})

    def _apply_kwin_blur(self): #vers 1
        try:
            message = glass.set_kwin_blur(self._kwin_blur_on.isChecked(), self._kwin_blur_strength.value(),
                                          self._kwin_noise.value())
        except (OSError, ValueError, subprocess.CalledProcessError) as error:
            message = f"Could not change KWin: {error}"
        self._kwin_blur_status.setText(message)
