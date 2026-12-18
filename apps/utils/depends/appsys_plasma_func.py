#this belongs in apps/utils/depends/appsys_plasma_func.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - App Settings Plasma Style dialog

"""
Plasma Style dialog - panel, popup and tooltip see-through, blur, contrast, corners and shadow
for the selected App Settings theme, previewed over the desktop wallpaper. Import the settings
of any Plasma style on this computer, keep them with the theme, and make a Plasma 6 style.
"""

##class AppsysPlasmaMixin: -
# _keep_plasma_style
# _show_plasma_style

##class PlasmaPreview: -
# _blurred
# _draw_frame
# _draw_piece
# __init__
# paintEvent
# set_look
# sizeHint
# _wallpaper

##class PlasmaStyleDialog: -
# _changed
# _fill_from
# _import_style
# __init__
# _keep
# _make
# options

import re
import shutil
from pathlib import Path

from PyQt6.QtCore import QByteArray, QPointF, QRectF, QSize, Qt
from PyQt6.QtGui import QColor, QFont, QImage, QLinearGradient, QPainter, QPixmap, QRadialGradient
from PyQt6.QtSvg import QSvgRenderer
from PyQt6.QtWidgets import (
    QCheckBox, QComboBox, QDialog, QFormLayout, QGridLayout, QGroupBox, QHBoxLayout, QLabel, QLineEdit,
    QListWidget, QListWidgetItem, QMessageBox, QPushButton, QSlider, QSpinBox, QVBoxLayout, QWidget)

from apps.utils.depends import appsys_plasma_style as plasma
from apps.utils.depends.appsys_theme_read import parts_from_theme, theme_from_parts
from apps.utils.depends.appsys_theme_write import safe_name

_PIECES = ("topleft", "top", "topright", "left", "center", "right", "bottomleft", "bottom", "bottomright")
_SLIDERS = (("panel_opacity", "Panel", "How solid a normal panel is"),
            ("translucent_opacity", "See-through panel", "Panel set to Translucent, or Adaptive with no window maximised"),
            ("popup_opacity", "Popups", "Popups, Add Widgets, KRunner and desktop widgets"),
            ("tooltip_opacity", "Tooltips", "Tooltips"),
            ("border_opacity", "Outline strength", "How strong the outline is"))
_SPINS = (("radius", "Corners", "Corner size of popups and tooltips"), ("panel_radius", "Panel corners", "Shows on floating panels"),
          ("border", "Outline", "Outline width"), ("shadow", "Shadow", "Shadow size, 0 for none"))
_CHECKS = (("blur", "Blur behind", "Blur what is behind see-through parts (KWin Blur effect)"),
           ("contrast", "Background contrast", "Keep text readable on see-through parts (KWin Background Contrast effect)"),
           ("adaptive", "Adaptive", "Adaptive panels go solid when a window is maximised"))


class PlasmaPreview(QWidget): #vers 1
    """Wallpaper with a panel, a popup and a tooltip drawn from the generated style."""

    def __init__(self, parent=None): #vers 1
        super().__init__(parent)
        self.setMinimumSize(520, 300)
        self._wall = self._wallpaper()
        self._parts, self._o, self._mode = None, dict(plasma.PLASMA_DEFAULTS), "Normal"
        self._svgs = {}

    def sizeHint(self): #vers 1
        return QSize(640, 360)

    def _wallpaper(self) -> QImage: #vers 1
        """The Plasma desktop wallpaper, or a colourful one so blur shows."""
        rc = Path.home() / ".config/plasma-org.kde.plasma.desktop-appletsrc"
        if rc.is_file():
            for match in re.finditer(r"(?m)^Image=(?:file://)?(.+)$", rc.read_text(encoding="utf-8", errors="replace")):
                path = Path(match.group(1).strip())
                if path.is_dir():                        # a wallpaper package
                    found = sorted((path / "contents/images").glob("*.*"))
                    path = found[-1] if found else path
                if path.is_file() and not QImage(str(path)).isNull():
                    return QImage(str(path))
        image = QImage(640, 360, QImage.Format.Format_RGB32)
        p = QPainter(image)
        sky = QLinearGradient(0, 0, 0, 360)
        sky.setColorAt(0, QColor("#1d3557"))
        sky.setColorAt(1, QColor("#e76f51"))
        p.fillRect(image.rect(), sky)
        for x, y, r, c in ((120, 300, 120, "#f4a261"), (420, 320, 150, "#2a9d8f"), (560, 120, 70, "#e9c46a"),
                           (260, 200, 60, "#ffffff"), (40, 120, 50, "#a8dadc")):
            glow = QRadialGradient(QPointF(x, y), r)
            glow.setColorAt(0, QColor(c))
            glow.setColorAt(1, QColor(0, 0, 0, 0))
            p.setBrush(glow)
            p.setPen(Qt.PenStyle.NoPen)
            p.drawEllipse(QPointF(x, y), r, r)
        p.end()
        return image

    def set_look(self, parts, options, mode): #vers 1
        """parts: theme colours (parts_from_theme); mode: Normal, Translucent or Opaque panel."""
        self._parts, self._o, self._mode = parts, options, mode
        o, back, ink = options, parts["window"], parts["window_text"]
        panel = {"Window": None, "Title bar": parts["title"], "Accent": parts["accent"]}.get(o["panel_color"])
        alpha = {"Normal": o["panel_opacity"], "Translucent": o["translucent_opacity"], "Opaque": 1}[mode]
        margin = max(6, int(o["radius"]) // 2 + 4)

        def svg(text):
            return QSvgRenderer(QByteArray(text.encode()))
        self._svgs = {
            "panel": svg(plasma.frame_svg(back, ink, alpha, o["panel_radius"], o["border"], o["border_opacity"],
                                          o["shadow"], int(o["border"]) + 2, panel)),
            "popup": svg(plasma.frame_svg(back, ink, o["popup_opacity"], o["radius"], o["border"], o["border_opacity"],
                                          o["shadow"], margin)),
            "tooltip": svg(plasma.frame_svg(back, ink, o["tooltip_opacity"], o["radius"], o["border"],
                                            o["border_opacity"], max(0, int(o["shadow"]) // 2), margin))}
        self.update()

    def _draw_piece(self, p, r, prefix, rect): #vers 1
        """Nine-piece frame; corners at their own size."""
        def size(name):
            return r.boundsOnElement(f"{prefix}{name}").size() if r.elementExists(f"{prefix}{name}") else None
        tl, br = size("topleft"), size("bottomright")
        if not tl or not br:
            return
        xs = [round(v) for v in (rect.left(), rect.left() + tl.width(), rect.right() - br.width(), rect.right())]
        ys = [round(v) for v in (rect.top(), rect.top() + tl.height(), rect.bottom() - br.height(), rect.bottom())]
        for i, piece in enumerate(_PIECES):
            if r.elementExists(f"{prefix}{piece}"):
                col, row = i % 3, i // 3
                r.render(p, f"{prefix}{piece}", QRectF(xs[col], ys[row], xs[col + 1] - xs[col], ys[row + 1] - ys[row]))

    def _blurred(self, wall, rect) -> QImage: #vers 1
        """The wallpaper under rect, blurred as KWin would."""
        part = wall.copy(rect.toRect())
        small = part.scaled(max(1, part.width() // 10), max(1, part.height() // 10),
                            Qt.AspectRatioMode.IgnoreAspectRatio, Qt.TransformationMode.SmoothTransformation)
        small = small.scaled(max(1, small.width() * 2), max(1, small.height() * 2),
                             Qt.AspectRatioMode.IgnoreAspectRatio, Qt.TransformationMode.SmoothTransformation)
        return small.scaled(part.size(), Qt.AspectRatioMode.IgnoreAspectRatio, Qt.TransformationMode.SmoothTransformation)

    def _draw_frame(self, p, wall, kind, rect): #vers 1
        r = self._svgs[kind]
        if self._o["shadow"] and kind != "panel":
            s = int(self._o["shadow"]) if kind == "popup" else int(self._o["shadow"]) // 2
            self._draw_piece(p, r, "shadow-", rect.adjusted(-s, -s, s, s))
        if self._o["blur"]:
            clip = QPixmap(rect.size().toSize())          # blur only inside the frame's own shape
            clip.fill(Qt.GlobalColor.transparent)
            q = QPainter(clip)
            self._draw_piece(q, r, "mask-", QRectF(0, 0, rect.width(), rect.height()))
            q.setCompositionMode(QPainter.CompositionMode.CompositionMode_SourceIn)
            q.drawImage(0, 0, self._blurred(wall, rect))
            q.end()
            p.drawPixmap(rect.topLeft(), clip)
        self._draw_piece(p, r, "", rect)

    def paintEvent(self, _event): #vers 1
        if not self._parts:
            return
        p = QPainter(self)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        wall = self._wall.scaled(self.size(), Qt.AspectRatioMode.KeepAspectRatioByExpanding,
                                 Qt.TransformationMode.SmoothTransformation).copy(self.rect())
        p.drawImage(0, 0, wall)
        w, h, ink = self.width(), self.height(), QColor(self._parts["window_text"])
        if self._o["panel_color"] == "Title bar":
            ink = QColor(self._parts["title_text"])
        floating = int(self._o["panel_radius"]) > 0
        gap = 8 if floating else 0
        panel = QRectF(gap + (w * 0.1 if floating else 0), h - 44 - gap, w - 2 * gap - (w * 0.2 if floating else 0), 44)
        self._draw_frame(p, wall, "panel", panel)
        p.setPen(Qt.PenStyle.NoPen)
        for i in range(5):                                 # task buttons
            p.setBrush(QColor(self._parts["accent"]) if i == 1 else QColor(ink.red(), ink.green(), ink.blue(), 60))
            p.drawRoundedRect(QRectF(panel.left() + 12 + i * 40, panel.top() + 8, 30, 28), 4, 4)
        font = QFont(self.font())
        font.setPointSizeF(font.pointSizeF() + 1)
        p.setFont(font)
        p.setPen(ink)
        p.drawText(QRectF(panel.right() - 70, panel.top(), 60, panel.height()), Qt.AlignmentFlag.AlignCenter, "14:28")
        popup = QRectF(panel.right() - 250, panel.top() - 170, 240, 160)
        self._draw_frame(p, wall, "popup", popup)
        p.setPen(QColor(self._parts["window_text"]))
        p.drawText(popup.adjusted(14, 10, -14, -10), Qt.AlignmentFlag.AlignTop, "Friday 18 December")
        small = QFont(self.font())
        p.setFont(small)
        for row in range(4):
            p.drawText(popup.adjusted(14, 40 + row * 24, -14, 0), Qt.AlignmentFlag.AlignTop,
                       ("Mo Tu We Th Fr Sa Su", " 7   8   9  10  11  12  13", "14  15  16  17  18  19  20",
                        "21  22  23  24  25  26  27")[row])
        tip = QRectF(panel.left() + 40, panel.top() - 42, 150, 32)
        self._draw_frame(p, wall, "tooltip", tip)
        p.drawText(tip, Qt.AlignmentFlag.AlignCenter, "Media Archival Workshop")
        p.end()


class PlasmaStyleDialog(QDialog): #vers 1
    """Settings on the left, preview on the right, Plasma styles to borrow from below."""

    def __init__(self, theme, keep=None, parent=None): #vers 1
        """theme: App Settings theme with its unsaved colours; keep(options) saves them with it."""
        super().__init__(parent)
        self.setWindowTitle("Plasma Style")
        self.resize(1000, 640)
        self._theme, self._keep_with = theme, keep
        self._parts = parts_from_theme(theme)
        start = {**plasma.PLASMA_DEFAULTS, **(theme.get("plasma_style") or {})}
        grid = QGridLayout(self)

        box = QGroupBox(f"Plasma look of {theme.get('name', 'this theme')}")
        form = QFormLayout(box)
        self.panel_color = QComboBox()
        self.panel_color.addItems(plasma.PANEL_COLORS)
        self.panel_color.setToolTip("Which theme colour the panel is")
        self.panel_color.currentIndexChanged.connect(self._changed)
        form.addRow("Panel colour", self.panel_color)
        self.controls = {}
        for key, text, tip in _SLIDERS:
            slider = QSlider(Qt.Orientation.Horizontal)
            slider.setRange(0, 100)
            slider.setToolTip(tip)
            slider.valueChanged.connect(self._changed)
            form.addRow(text, slider)
            self.controls[key] = slider
        for key, text, tip in _SPINS:
            spin = QSpinBox()
            spin.setRange(0, 40)
            spin.setToolTip(tip)
            spin.valueChanged.connect(self._changed)
            form.addRow(text, spin)
            self.controls[key] = spin
        for key, text, tip in _CHECKS:
            check = QCheckBox(text)
            check.setToolTip(tip)
            check.toggled.connect(self._changed)
            form.addRow("", check)
            self.controls[key] = check
        self.mode = QComboBox()
        self.mode.addItems(("Normal", "Translucent", "Opaque"))
        self.mode.setToolTip("Preview the panel as Plasma's panel opacity setting would show it")
        self.mode.currentIndexChanged.connect(self._changed)
        form.addRow("Preview panel as", self.mode)
        grid.addWidget(box, 0, 0)

        self.preview = PlasmaPreview()
        grid.addWidget(self.preview, 0, 1)

        borrow = QGroupBox("Plasma styles on this computer")
        row = QHBoxLayout(borrow)
        self.styles = QListWidget()
        for name, folder in plasma.find_plasma_styles():
            item = QListWidgetItem(name)
            item.setData(Qt.ItemDataRole.UserRole, str(folder))
            item.setToolTip(str(folder))
            self.styles.addItem(item)
        self.styles.setMaximumHeight(110)
        row.addWidget(self.styles, 1)
        side = QVBoxLayout()
        for text, tip, slot in (("Use Its Look", "Take see-through, blur, corners and shadow from this style", lambda: self._import_style(False)),
                                ("Import As Theme", "Make an App Settings theme from its colours and look", lambda: self._import_style(True))):
            button = QPushButton(text)
            button.setToolTip(tip)
            button.clicked.connect(slot)
            side.addWidget(button)
        side.addStretch(1)
        row.addLayout(side)
        grid.addWidget(borrow, 1, 0, 1, 2)

        bottom = QHBoxLayout()
        bottom.addWidget(QLabel("Style name"))
        self.name = QLineEdit(str(theme.get("name", "Theme")))
        bottom.addWidget(self.name, 1)
        self.use_now = QCheckBox("Use it now")
        self.use_now.setToolTip("Switch Plasma to this style straight away")
        bottom.addWidget(self.use_now)
        for text, tip, slot in (("Keep With Theme", "Save these settings in the App Settings theme", self._keep),
                                ("Make Style", "Save a Plasma style in your Plasma styles folder", self._make),
                                ("Close", "", self.accept)):
            button = QPushButton(text)
            if tip:
                button.setToolTip(tip)
            button.clicked.connect(slot)
            bottom.addWidget(button)
        grid.addLayout(bottom, 2, 0, 1, 2)
        self.status = QLabel("")
        self.status.setWordWrap(True)
        grid.addWidget(self.status, 3, 0, 1, 2)
        grid.setColumnStretch(1, 1)
        self._fill_from(start)

    def options(self) -> dict: #vers 1
        o = {"panel_color": self.panel_color.currentText()}
        for key, control in self.controls.items():
            if isinstance(control, QSlider):
                o[key] = control.value() / 100
            elif isinstance(control, QSpinBox):
                o[key] = control.value()
            else:
                o[key] = control.isChecked()
        return o

    def _fill_from(self, o): #vers 1
        for control in [self.panel_color, *self.controls.values()]:
            control.blockSignals(True)
        self.panel_color.setCurrentText(o.get("panel_color", "Window"))
        for key, control in self.controls.items():
            if isinstance(control, QSlider):
                control.setValue(round(float(o[key]) * 100))
            elif isinstance(control, QSpinBox):
                control.setValue(int(o[key]))
            else:
                control.setChecked(bool(o[key]))
        for control in [self.panel_color, *self.controls.values()]:
            control.blockSignals(False)
        self._changed()

    def _changed(self, *_args): #vers 1
        self.preview.set_look(self._parts, self.options(), self.mode.currentText())

    def _import_style(self, as_theme): #vers 1
        item = self.styles.currentItem()
        if not item:
            self.status.setText("Pick a Plasma style first.")
            return
        try:
            found = plasma.read_plasma_style(item.data(Qt.ItemDataRole.UserRole))
        except (OSError, ValueError) as error:
            self.status.setText(f"Could not read {item.text()}: {error}")
            return
        if as_theme:
            if not found["parts"]:
                self.status.setText(f"{item.text()} has no colours of its own (it follows your colour scheme), "
                                    "so only its look can be used.")
                return
            theme = theme_from_parts(found["parts"], "KDE / Plasma")
            theme["plasma_style"] = found["options"]
            owner = self.parent()
            key = owner._import_theme(theme, self) if owner and hasattr(owner, "_import_theme") else ""
            self.status.setText(f"Saved as the theme {key}. Pick it in the theme list to use it." if key else "Not imported.")
            return
        self._fill_from(found["options"])
        self.status.setText(f"Using the look of {item.text()}. Colours stay those of {self._theme.get('name')}.")

    def _keep(self): #vers 1
        if not self._keep_with:
            self.status.setText("Open this from App Settings to keep it with a theme.")
            return
        self.status.setText(self._keep_with(self.options()))

    def _make(self): #vers 1
        name = safe_name(self.name.text().strip() or "Theme")
        folder = plasma.plasma_folders()[0] / name
        if folder.exists():
            if QMessageBox.question(self, "Plasma Style", f"A Plasma style called {name} is already there. Replace it?"
                                    ) != QMessageBox.StandardButton.Yes:
                return
            shutil.rmtree(folder)
        try:
            plasma.write_plasma_style({**self._parts, "name": self.name.text().strip() or name}, folder, self.options())
        except OSError as error:
            self.status.setText(f"Could not save: {error}")
            return
        message = plasma.apply_style(name) if self.use_now.isChecked() else \
            "Saved. Pick it in System Settings > Plasma Style."
        self.status.setText(f"{folder}\n{message}")


class AppsysPlasmaMixin: #vers 1
    """Opens the Plasma Style dialog from the settings window."""

    def _keep_plasma_style(self, key, options) -> str: #vers 1
        """Save Plasma style settings into the theme's file."""
        theme = self.app_settings.themes.get(key)
        if theme is None:
            return f"No theme {key} to keep them with."
        theme["plasma_style"] = options
        if self.app_settings.save_theme_to_file(key, theme):
            return f"Kept with the theme {key}."
        return f"Could not save the theme {key}."

    def _show_plasma_style(self): #vers 1
        key = self.theme_selector_combo.currentData() or self.app_settings.current_settings.get("theme")
        theme = self._current_theme_data()
        PlasmaStyleDialog(theme, lambda o: self._keep_plasma_style(key, o), self).exec()
