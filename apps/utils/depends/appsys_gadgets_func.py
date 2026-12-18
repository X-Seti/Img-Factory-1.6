#this belongs in apps/utils/depends/appsys_gadgets_func.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - App Settings window gadgets dialog

"""
Window Gadgets dialog - pick a gadget set and a window theme, see them together,
and save the theme with the new gadgets for KDE Plasma. Import and export gadget sets.
"""

##class AppsysGadgetsMixin: -
# _show_window_gadgets


##class GadgetPreview: -
# _draw_bar
# _draw_frame
# _draw_window
# __init__
# paintEvent
# set_view
# sizeHint

##class WindowGadgetsDialog: -
# _delete
# _export
# _fill_sets
# _import
# __init__
# _make
# _name_edited
# _refresh
# _selected_set
# _selected_theme
# _take_from_theme
# _tune_changed
# _tune_values

from pathlib import Path

from PyQt6.QtCore import QByteArray, QRectF, QSize, Qt
from PyQt6.QtGui import QColor, QFont, QPainter, QPalette
from PyQt6.QtSvg import QSvgRenderer
from PyQt6.QtWidgets import (
    QCheckBox, QComboBox, QDialog, QFileDialog, QGridLayout, QGroupBox, QHBoxLayout, QLabel, QLineEdit, QListWidget,
    QListWidgetItem, QMessageBox, QPushButton, QSpinBox, QVBoxLayout, QWidget)

from apps.utils.depends import appsys_gadgets as gadgets

_ORDER = ("minimize", "maximize", "close")                # gadgets shown on the sample windows
TUNE = (("Width", "ButtonWidth", "Width of each gadget"), ("Height", "ButtonHeight", "Height of each gadget"),
        ("Spacing", "ButtonSpacing", "Gap between gadgets"), ("Top", "ButtonMarginTop", "Gap above the gadgets"),
        ("Left edge", "TitleEdgeLeft", "Gap between the left side and the first gadget"),
        ("Right edge", "TitleEdgeRight", "Gap between the right side and the last gadget"))
_PIECES = ("topleft", "top", "topright", "left", "center", "right", "bottomleft", "bottom", "bottomright")


class GadgetPreview(QWidget): #vers 1
    """Two sample windows (active and inactive) and every state of each gadget."""

    def __init__(self, parent=None): #vers 1
        super().__init__(parent)
        self._theme, self._frame, self._gadgets, self._size, self._widths = None, None, {}, (18, 18, 2), {}
        self._tune = {}
        self.setMinimumHeight(300)

    def sizeHint(self): #vers 1
        return QSize(560, 320)

    def set_view(self, theme, pictures, width, height, spacing, widths, tune=None): #vers 1
        """theme: read_aurorae() result or None for a plain title bar. tune: [Layout] values chosen by hand."""
        self._tune = tune or {}
        width = self._tune.get("ButtonWidth", width)
        height = self._tune.get("ButtonHeight", height)
        spacing = self._tune.get("ButtonSpacing", spacing)
        self._theme = theme
        self._frame = None
        if theme and (theme["folder"] / "decoration.svg").is_file():
            self._frame = QSvgRenderer(str(theme["folder"] / "decoration.svg"))
        elif theme and (theme["folder"] / "decoration.svgz").is_file():
            self._frame = QSvgRenderer(str(theme["folder"] / "decoration.svgz"))
        self._gadgets = {b: QSvgRenderer(QByteArray(data)) for b, data in pictures.items()}
        self._size, self._widths = (width, height, spacing), widths
        self.update()

    def _draw_frame(self, p, rect, prefix): #vers 1
        """Nine-piece frame from decoration.svg, corners at their own size."""
        r = self._frame
        if not r.elementExists(f"{prefix}-center"):
            prefix = "decoration"
        size = {k: r.boundsOnElement(f"{prefix}-{k}").size() if r.elementExists(f"{prefix}-{k}") else None
                for k in _PIECES}
        left = (size["topleft"] or size["left"]).width() if (size["topleft"] or size["left"]) else 0
        right = (size["topright"] or size["right"]).width() if (size["topright"] or size["right"]) else 0
        top = (size["topleft"] or size["top"]).height() if (size["topleft"] or size["top"]) else 0
        bottom = (size["bottomleft"] or size["bottom"]).height() if (size["bottomleft"] or size["bottom"]) else 0
        xs = (rect.left(), rect.left() + left, rect.right() - right, rect.right())
        ys = (rect.top(), rect.top() + top, rect.bottom() - bottom, rect.bottom())
        for i, piece in enumerate(_PIECES):
            if size[piece]:
                col, row = i % 3, i // 3
                r.render(p, f"{prefix}-{piece}",
                         QRectF(xs[col], ys[row], xs[col + 1] - xs[col], ys[row + 1] - ys[row]))

    def _draw_window(self, p, x, y, w, h, active): #vers 1
        theme, (bw, bh, gap) = self._theme, self._size
        pal = self.palette()
        if theme:
            lay = theme["layout"]

            def n(key, default=0):
                if key in self._tune:
                    return self._tune[key]
                try:
                    return int(float(lay.get(key, default)))
                except ValueError:
                    return default
            pad = (n("PaddingLeft"), n("PaddingTop"), n("PaddingRight"), n("PaddingBottom"))
            title_h = max(theme["title_height"], bh)
            bar = n("TitleEdgeTop") + title_h + n("TitleEdgeBottom")
            border = (n("BorderLeft"), n("BorderRight"), n("BorderBottom"))
            outer = QRectF(x - border[0] - pad[0], y - bar - pad[1],
                           w + border[0] + border[1] + pad[0] + pad[2], h + bar + border[2] + pad[1] + pad[3])
            if self._frame:
                self._draw_frame(p, outer, "decoration" if active else "decoration-inactive")
            button_y = y - bar + n("TitleEdgeTop") + n("ButtonMarginTop", max(0, (title_h - bh) // 2))
            right = x + w + border[1] - n("TitleEdgeRight")
            ink = QColor(theme["text"] if active else theme["inactive_text"])
        else:
            bar = max(22, bh + 6)
            p.fillRect(QRectF(x - 3, y - bar, w + 6, h + bar + 3),
                       pal.color(QPalette.ColorRole.Highlight if active else QPalette.ColorRole.Mid))
            button_y = y - bar + self._tune.get("ButtonMarginTop", (bar - bh) // 2)
            right = x + w - self._tune.get("TitleEdgeRight", 2)
            ink = pal.color(QPalette.ColorRole.HighlightedText if active else QPalette.ColorRole.Text)
        p.fillRect(QRectF(x, y, w, h), pal.color(QPalette.ColorRole.Base))
        state = "active" if active else "inactive"
        for button in reversed(_ORDER):
            renderer = self._gadgets.get("restore" if button == "maximize" and not active else button)
            right -= self._widths.get(button) or bw
            if renderer and renderer.elementExists(f"{state}-center"):
                renderer.render(p, f"{state}-center", QRectF(right, button_y, self._widths.get(button) or bw, bh))
            right -= gap
        font = QFont(self.font())
        font.setBold(True)
        p.setFont(font)
        p.setPen(ink)
        p.drawText(QRectF(x + 8, button_y, right - x - 12, bh), Qt.AlignmentFlag.AlignVCenter,
                   "Active window" if active else "Inactive window")

    def _draw_bar(self, p, rect, active): #vers 1
        """A piece of title bar behind a gadget."""
        r = self._frame
        name = "decoration-top" if active else "decoration-inactive-top"
        if r and not r.elementExists(name):
            name = "decoration-top"
        if r and r.elementExists(name):
            bounds = r.boundsOnElement(name)                  # the bar part of the piece, below any shadow padding
            pad = int(float(self._theme["layout"].get("PaddingTop", 0) or 0))
            scale = rect.height() / max(1.0, bounds.height() - pad)
            p.save()
            p.setClipRect(rect)
            r.render(p, name, QRectF(rect.left(), rect.top() - pad * scale, rect.width(), bounds.height() * scale))
            p.restore()
        else:
            role = QPalette.ColorRole.Highlight if active else QPalette.ColorRole.Mid
            p.fillRect(rect, self.palette().color(role))

    def paintEvent(self, _event): #vers 1
        p = QPainter(self)
        p.setRenderHint(QPainter.RenderHint.Antialiasing)
        p.fillRect(self.rect(), self.palette().color(QPalette.ColorRole.Window).darker(115))
        top = 60
        self._draw_window(p, 50, top, 220, 70, True)
        self._draw_window(p, 330, top, 220, 70, False)
        # every state of each gadget, twice size
        bw, bh, _gap = self._size
        zoom = min(2.0, 26 / max(bh, 1))
        y = top + 140
        p.setPen(self.palette().color(QPalette.ColorRole.WindowText))
        small = QFont(self.font())
        small.setPointSizeF(max(6.5, small.pointSizeF() - 1.5))
        p.setFont(small)
        for col, state in enumerate(gadgets.STATES):          # second row of labels: inactive window
            first, _, second = state.partition("-")
            p.drawText(QRectF(110 + col * 56, y - 30, 56, 28), Qt.AlignmentFlag.AlignCenter,
                       first.replace("deactivated", "off") + ("\n(inactive)" if second else ""))
        for row, button in enumerate(("close", "minimize", "maximize", "restore")):
            p.drawText(QRectF(10, y + row * (bh * zoom + 4), 95, bh * zoom), Qt.AlignmentFlag.AlignVCenter, button)
            renderer = self._gadgets.get(button)
            w = min(self._widths.get(button) or bw, 54 / zoom)
            for col, state in enumerate(gadgets.STATES):
                cell = QRectF(110 + col * 56 + 1, y + row * (bh * zoom + 4) - 2, 54, bh * zoom + 4)
                self._draw_bar(p, cell, "inactive" not in state)   # gadgets are made for their title bar
                if renderer and renderer.elementExists(f"{state}-center"):
                    renderer.render(p, f"{state}-center",
                                    QRectF(110 + col * 56 + (56 - w * zoom) / 2, y + row * (bh * zoom + 4),
                                           w * zoom, bh * zoom))
        p.end()


class WindowGadgetsDialog(QDialog): #vers 1
    """Gadget sets on the left, a window theme and the preview on the right."""

    def __init__(self, parent=None): #vers 1
        super().__init__(parent)
        self.setWindowTitle("Window Gadgets")
        self.resize(880, 560)
        self._name_touched = False
        grid = QGridLayout(self)

        left = QVBoxLayout()
        left.addWidget(QLabel("Gadget sets"))
        self.sets = QListWidget()
        self.sets.currentRowChanged.connect(self._refresh)
        left.addWidget(self.sets, 1)
        row = QHBoxLayout()
        for text, tip, slot in (("Import...", "Gadgets from an Aurorae theme, an Emerald theme or a saved set", self._import),
                                ("Export...", "Save this set to share", self._export),
                                ("Delete", "Remove an imported set", self._delete)):
            button = QPushButton(text)
            button.setToolTip(tip)
            button.clicked.connect(slot)
            row.addWidget(button)
        left.addLayout(row)
        grid.addLayout(left, 0, 0, 2, 1)

        top = QHBoxLayout()
        top.addWidget(QLabel("Window theme"))
        self.themes = QComboBox()
        self.themes.addItem("Plain title bar (App Settings colours)", None)
        for name, folder in gadgets.find_aurorae_themes():
            self.themes.addItem(name, str(folder))
        self.themes.currentIndexChanged.connect(self._refresh)
        top.addWidget(self.themes, 1)
        take = QPushButton("Take Its Gadgets")
        take.setToolTip("Add this theme's own gadgets to your sets")
        take.clicked.connect(self._take_from_theme)
        top.addWidget(take)
        grid.addLayout(top, 0, 1)

        right = QVBoxLayout()
        self.preview = GadgetPreview()
        right.addWidget(self.preview, 1)
        tune_box = QGroupBox("Fine tune")
        tune_row = QHBoxLayout(tune_box)
        self.tune = {}
        for text, key, tip in TUNE:
            tune_row.addWidget(QLabel(text))
            spin = QSpinBox()
            spin.setRange(0, 99)
            spin.setToolTip(tip)
            spin.valueChanged.connect(self._tune_changed)
            tune_row.addWidget(spin)
            self.tune[key] = spin
        tune_row.addStretch(1)
        right.addWidget(tune_box)
        form = QHBoxLayout()
        form.addWidget(QLabel("Save as"))
        self.new_name = QLineEdit()
        self.new_name.textEdited.connect(self._name_edited)
        form.addWidget(self.new_name, 1)
        self.use_now = QCheckBox("Use it now")
        self.use_now.setToolTip("Make it your KDE Plasma window decoration straight away")
        form.addWidget(self.use_now)
        make = QPushButton("Make Theme")
        make.setToolTip("Save the window theme with these gadgets in your Aurorae themes")
        make.clicked.connect(self._make)
        form.addWidget(make)
        right.addLayout(form)
        self.status = QLabel("")
        self.status.setWordWrap(True)
        right.addWidget(self.status)
        close = QPushButton("Close")
        close.clicked.connect(self.accept)
        right.addWidget(close, 0, Qt.AlignmentFlag.AlignRight)
        grid.addLayout(right, 1, 1)
        grid.setColumnStretch(1, 1)

        self._fill_sets()
        if self.themes.count() > 1:
            self.themes.setCurrentIndex(1)

    def _fill_sets(self, select=None): #vers 1
        self.sets.blockSignals(True)
        self.sets.clear()
        for info in gadgets.list_sets():
            item = QListWidgetItem(info["name"])
            item.setToolTip(info["source"])
            item.setData(Qt.ItemDataRole.UserRole, info["name"])
            self.sets.addItem(item)
            if info["name"] == select:
                self.sets.setCurrentItem(item)
        if self.sets.currentRow() < 0:
            self.sets.setCurrentRow(0)
        self.sets.blockSignals(False)
        self._refresh()

    def _selected_set(self): #vers 1
        item = self.sets.currentItem()
        return item.data(Qt.ItemDataRole.UserRole) if item else None

    def _selected_theme(self): #vers 1
        folder = self.themes.currentData()
        return gadgets.read_aurorae(folder) if folder else None

    def _name_edited(self, _text): #vers 1
        self._name_touched = True

    def _refresh(self, *_args): #vers 1
        name, theme = self._selected_set(), self._selected_theme()
        if not name:
            return
        try:
            pictures, w, h, gap, widths = gadgets.gadget_pictures(name, theme)
        except (OSError, ValueError, KeyError) as error:
            self.status.setText(f"Could not read {name}: {error}")
            return
        lay = theme["layout"] if theme else {}
        start = {"ButtonWidth": w, "ButtonHeight": h, "ButtonSpacing": gap,
                 "ButtonMarginTop": max(0, ((theme["title_height"] if theme else max(22, h + 6)) - h) // 2),
                 "TitleEdgeLeft": int(float(lay.get("TitleEdgeLeft", 2) or 2)),
                 "TitleEdgeRight": int(float(lay.get("TitleEdgeRight", 2) or 2))}
        for key, spin in self.tune.items():                 # each set and theme starts from its own sizes
            spin.blockSignals(True)
            spin.setValue(start[key])
            spin.blockSignals(False)
        self.tune["ButtonWidth"].setEnabled(not widths)       # sets with their own widths keep them
        self._view = (theme, pictures, w, h, gap, widths)
        self.preview.set_view(*self._view, self._tune_values())
        if not self._name_touched:
            self.new_name.setText(f"{theme['name']}-{name}" if theme else "")
        self.status.setText(gadgets.set_info(name)["source"])

    def _tune_values(self) -> dict: #vers 1
        return {key: spin.value() for key, spin in self.tune.items() if spin.isEnabled()}

    def _tune_changed(self, _value): #vers 1
        if getattr(self, "_view", None):
            self.preview.set_view(*self._view, self._tune_values())

    def _import(self): #vers 1
        path, _ = QFileDialog.getOpenFileName(
            self, "Import gadgets", str(Path.home()),
            "Gadgets (*.emerald *.tar.gz *.tgz theme.ini *rc);;All files (*)")
        if not path:
            return
        path = Path(path)
        if path.name.endswith("rc") and path.name == f"{path.parent.name}rc":
            path = path.parent                           # picked an Aurorae theme's rc file
        try:
            self._fill_sets(gadgets.import_gadgets(path))
        except (OSError, ValueError, KeyError, StopIteration) as error:
            QMessageBox.warning(self, "Import gadgets", f"Could not import {path.name}:\n{error}")

    def _take_from_theme(self): #vers 1
        theme = self._selected_theme()
        if not theme:
            return
        try:
            self._fill_sets(gadgets.import_aurorae(theme["folder"]))
        except (OSError, ValueError) as error:
            QMessageBox.warning(self, "Take gadgets", str(error))

    def _export(self): #vers 1
        name = self._selected_set()
        path, _ = QFileDialog.getSaveFileName(self, "Export gadgets", str(Path.home() / f"{name}-gadgets.tar.gz"),
                                              "Gadget set (*.tar.gz)")
        if path:
            saved = gadgets.export_set(name, path, self._selected_theme())
            self.status.setText(f"Saved {saved}")

    def _delete(self): #vers 1
        name = self._selected_set()
        if name in gadgets.STYLES:
            self.status.setText("Built-in styles can't be deleted.")
            return
        if QMessageBox.question(self, "Delete gadgets", f"Delete the gadget set {name}?") == QMessageBox.StandardButton.Yes:
            gadgets.delete_set(name)
            self._fill_sets()

    def _make(self): #vers 1
        theme, name = self._selected_theme(), self.new_name.text().strip()
        if not theme:
            self.status.setText("Pick a window theme first: gadgets go onto an Aurorae theme.")
            return
        if not name:
            self.status.setText("Give the new theme a name.")
            return
        try:
            out = gadgets.swap_gadgets(theme["folder"], self._selected_set(), name, tune=self._tune_values())
            message = gadgets.install_theme(out.name, self.use_now.isChecked())
        except (OSError, ValueError) as error:
            self.status.setText(f"Could not make {name}: {error}")
            return
        self.status.setText(f"{out}\n{message}")
        if self.themes.findText(out.name) < 0:
            self.themes.addItem(out.name, str(out))


class AppsysGadgetsMixin: #vers 1
    """Opens the Window Gadgets dialog from the settings window."""

    def _show_window_gadgets(self): #vers 1
        WindowGadgetsDialog(self).exec()
