#this belongs in apps/utils/depends/appsys_gallery_func.py - Version: 1
# X-Seti - December16 2026 - IMG Factory 1.6 - App Settings theme gallery, import and export

"""
Theme gallery - small previews of your themes and of the desktop themes found on this computer;
import desktop themes into App Settings and export App Settings themes for the desktop.
"""

##class AppsysGalleryMixin: -
# _current_theme_data
# _export_theme
# _export_theme_data
# _import_theme
# _show_theme_gallery
# _show_theme_import

##class ThemeCard: -
# paint
# sizeHint

##class ThemeExportDialog: -
# _browse
# __init__
# _target_changed

##class ThemeGallery: -
# _build_top
# _chosen
# _context_text
# done
# _export
# _filter
# _from_path
# __init__
# _load_some
# _select
# _show_source
# _use

import copy
import json
import re
from pathlib import Path

from PyQt6.QtCore import QRect, QSize, Qt, QTimer
from PyQt6.QtGui import QColor, QFontMetrics, QPen
from PyQt6.QtWidgets import (
    QAbstractItemView, QComboBox, QDialog, QDialogButtonBox, QFileDialog, QFormLayout, QHBoxLayout, QLabel,
    QLineEdit, QListWidget, QListWidgetItem, QMessageBox, QPushButton, QStyle, QStyledItemDelegate, QVBoxLayout)

from apps.utils.depends.appsys_theme_read import (
    BORDER_ENGINES, ENGINES, find_themes, guess_engine, is_dark, parts_from_theme, read_theme, theme_from_parts)
from apps.utils.depends.appsys_theme_write import TARGETS, safe_name, write_theme

_ENTRY = Qt.ItemDataRole.UserRole                        # {"engine", "name", "path", "theme", "key", "parts"}
_MINE, _FOUND = "My Themes", "All On This Computer"


class ThemeCard(QStyledItemDelegate): #vers 1
    """Draws one theme as a small sample window."""

    def sizeHint(self, _option, _index) -> QSize: #vers 1
        return QSize(216, 190)

    def paint(self, p, option, index): #vers 1
        entry = index.data(_ENTRY)
        c, r = entry.get("parts"), option.rect.adjusted(8, 6, -8, -28)
        p.save()
        p.setFont(option.font)
        line = QFontMetrics(option.font).height() + 6
        if c:
            def text(rect, color, words, align=Qt.AlignmentFlag.AlignLeft): #vers 1
                p.setPen(QColor(color))
                p.drawText(rect.adjusted(6, 0, -6, 0), align | Qt.AlignmentFlag.AlignVCenter, words)
            p.fillRect(r, QColor(c["window"]))
            bar = QRect(r.left(), r.top(), r.width(), line)
            p.fillRect(bar, QColor(c["title"]))
            text(bar, c["title_text"], "Window Title", Qt.AlignmentFlag.AlignHCenter)
            row = QRect(r.left(), bar.bottom() + 5, r.width(), line)
            text(row, c["window_text"], "Window text")
            button = QRect(r.right() - 76, row.top(), 70, line)
            p.setPen(QPen(QColor(c["border"])))
            p.setBrush(QColor(c["button"]))
            p.drawRoundedRect(button, 3, 3)
            text(button, c["button_text"], "Button", Qt.AlignmentFlag.AlignHCenter)
            view = QRect(r.left() + 5, row.bottom() + 5, r.width() - 10, r.bottom() - row.bottom() - 9)
            p.fillRect(view, QColor(c["base"]))
            for i, (words, ink, back) in enumerate((("Normal text", "text", ""), ("Highlighted text", "highlight_text", "highlight"),
                                                    ("Disabled text", "disabled", ""))):
                row = QRect(view.left(), view.top() + i * line, view.width(), line)
                if row.bottom() > view.bottom() + 1:
                    break
                if back:
                    p.fillRect(row, QColor(c[back]))
                text(row, c[ink], words)
            p.setBrush(Qt.BrushStyle.NoBrush)
            p.setPen(QPen(QColor(c["border"])))
            p.drawRect(view)
            p.drawRect(r)
        chosen = bool(option.state & QStyle.StateFlag.State_Selected)
        label = QRect(option.rect.left() + 4, r.bottom() + 4, option.rect.width() - 8, 20)
        palette = option.palette
        if chosen:
            p.setPen(QPen(palette.highlight().color(), 3))
            p.setBrush(Qt.BrushStyle.NoBrush)
            p.drawRect(r.adjusted(-2, -2, 2, 2))
            p.fillRect(label, palette.highlight())
        p.setPen(palette.highlightedText().color() if chosen else palette.windowText().color())
        words = entry["name"] + ("" if entry["engine"] == _MINE else f"  ({entry['engine'].split(' ')[0]})")
        p.drawText(label, Qt.AlignmentFlag.AlignCenter,
                   QFontMetrics(option.font).elidedText(words, Qt.TextElideMode.ElideRight, label.width() - 4))
        p.restore()


class ThemeExportDialog(QDialog): #vers 1
    """Which desktop, and where to."""

    def __init__(self, name, parent=None): #vers 1
        super().__init__(parent)
        self.setWindowTitle(f"Export Theme - {name}")
        self.setMinimumWidth(520)
        form = QFormLayout(self)
        self.target = QComboBox()
        for key, (label, _folder, _where) in TARGETS.items():
            self.target.addItem(label, key)
        self.target.currentIndexChanged.connect(lambda _i: self._target_changed())
        form.addRow("Make:", self.target)
        row = QHBoxLayout()
        self.folder = QLineEdit()
        browse = QPushButton("Browse...")
        browse.clicked.connect(lambda _c=False: self._browse())
        row.addWidget(self.folder, 1)
        row.addWidget(browse)
        form.addRow("Folder:", row)
        self.hint = QLabel()
        self.hint.setWordWrap(True)
        form.addRow(self.hint)
        buttons = QDialogButtonBox(QDialogButtonBox.StandardButton.Cancel)
        buttons.addButton("Export", QDialogButtonBox.ButtonRole.AcceptRole)
        buttons.accepted.connect(self.accept)
        buttons.rejected.connect(self.reject)
        form.addRow(buttons)
        self._target_changed()

    def _target_changed(self): #vers 1
        _label, folder, where = TARGETS[self.target.currentData()]
        self.folder.setText(str(Path.home() / folder))
        self.hint.setText(f"Switch it on in {where}.")

    def _browse(self): #vers 1
        folder = QFileDialog.getExistingDirectory(self, "Export To", self.folder.text())
        if folder:
            self.folder.setText(folder)


class ThemeGallery(QDialog): #vers 1
    """Previews of your themes and the desktop's."""

    def __init__(self, dialog, source=_MINE): #vers 1
        super().__init__(dialog)
        self._dlg = dialog
        self._found = None                              # themes on this computer, looked up once
        self._waiting = []                              # items whose colours are still to be read
        self.setWindowTitle("Theme Gallery")
        self.resize(980, 680)
        layout = QVBoxLayout(self)
        layout.addLayout(self._build_top())
        self.list = QListWidget()
        self.list.setViewMode(QListWidget.ViewMode.IconMode)
        self.list.setResizeMode(QListWidget.ResizeMode.Adjust)
        self.list.setMovement(QListWidget.Movement.Static)
        self.list.setSelectionMode(QAbstractItemView.SelectionMode.ExtendedSelection)
        self.list.setUniformItemSizes(True)
        self.list.setSpacing(6)
        self.list.setVerticalScrollMode(QAbstractItemView.ScrollMode.ScrollPerPixel)
        self.list.setItemDelegate(ThemeCard(self.list))
        self.list.itemDoubleClicked.connect(lambda _item: self._use())
        self.list.itemSelectionChanged.connect(self._context_text)
        layout.addWidget(self.list, 1)
        self.status = QLabel()
        layout.addWidget(self.status)
        row = QHBoxLayout()
        for text, tip, slot in (("From File...", "Import a theme file", lambda: self._from_path(False)),
                                ("From Folder...", "Import a theme folder (GTK, xfwm4, Metacity)", lambda: self._from_path(True)),
                                ("Export...", "Save the selected theme for a desktop", self._export)):
            button = QPushButton(text)
            button.setToolTip(tip)
            button.clicked.connect(lambda _c=False, s=slot: s())
            row.addWidget(button)
        row.addStretch()
        self.use_button = QPushButton("Use")
        self.use_button.clicked.connect(lambda _c=False: self._use())
        close = QPushButton("Close")
        close.clicked.connect(self.reject)
        row.addWidget(self.use_button)
        row.addWidget(close)
        layout.addLayout(row)
        self._timer = QTimer(self, interval=0)
        self._timer.timeout.connect(self._load_some)
        self.source_combo.setCurrentText(source)
        self._show_source()
        self.source_combo.currentIndexChanged.connect(lambda _i: self._show_source())

    def _build_top(self) -> QHBoxLayout: #vers 1
        row = QHBoxLayout()
        self.source_combo = QComboBox()
        self.source_combo.addItems([_MINE, _FOUND, *ENGINES])
        row.addWidget(self.source_combo)
        self.search = QLineEdit()
        self.search.setPlaceholderText("Search...")
        self.search.textChanged.connect(lambda _t: self._filter())
        row.addWidget(self.search, 1)
        self.shade_combo = QComboBox()
        self.shade_combo.addItems(["Light and Dark", "Light", "Dark"])
        self.shade_combo.currentIndexChanged.connect(lambda _i: self._filter())
        row.addWidget(self.shade_combo)
        return row

    def _show_source(self): #vers 1
        """Fill the list; colours are read a few at a time so the window stays quick."""
        self.list.clear()
        source = self.source_combo.currentText()
        if source == _MINE:
            entries = [{"engine": _MINE, "name": str(theme.get("name", key)), "key": key, "theme": theme}
                       for key, theme in self._dlg.app_settings.themes.items() if theme.get("colors")]
        else:
            if self._found is None:
                self._found = find_themes()
            entries = [{"engine": engine, "name": name, "path": path} for engine, name, path in self._found
                       if source in (_FOUND, engine)]
        self._waiting = []
        for entry in sorted(entries, key=lambda e: e["name"].lower()):
            item = QListWidgetItem()
            item.setData(_ENTRY, entry)
            self.list.addItem(item)
            self._waiting.append(item)
        self._skipped = 0
        self._timer.start()
        self._select(self._dlg.theme_selector_combo.currentData())
        self._context_text()

    def _load_some(self): #vers 1
        """Read the colours of the next few themes; ones without any are taken out."""
        desktop = parts_from_theme(self._dlg._current_theme_data())
        for item in self._waiting[:6]:
            entry = dict(item.data(_ENTRY))
            try:
                if "theme" not in entry:
                    parts = read_theme(entry["engine"], entry["path"], desktop)
                    entry["theme"] = theme_from_parts(parts, entry["engine"], self._dlg._current_theme_data())
                entry["parts"] = parts_from_theme(entry["theme"])
            except Exception:                           # other people's files: anything can be in them
                self._skipped += 1
                self.list.takeItem(self.list.row(item))
                continue
            item.setData(_ENTRY, entry)
        self._waiting = self._waiting[6:]
        if not self._waiting:
            self._timer.stop()
            self._context_text()
        self._filter()

    def _filter(self): #vers 1
        words, shade = self.search.text().lower().strip(), self.shade_combo.currentIndex()
        for row in range(self.list.count()):
            item = self.list.item(row)
            entry = item.data(_ENTRY)
            parts = entry.get("parts")
            wrong = bool(shade and parts and is_dark(parts["window"]) != (shade == 2))
            item.setHidden(wrong or (words not in entry["name"].lower() and words not in entry["engine"].lower()))

    def _select(self, key): #vers 1
        for row in range(self.list.count()):
            if self.list.item(row).data(_ENTRY).get("key") == key and key:
                self.list.setCurrentRow(row)
                self.list.scrollToItem(self.list.item(row))

    def _chosen(self) -> list: #vers 1
        return [e for e in (item.data(_ENTRY) for item in self.list.selectedItems()) if e.get("parts")]

    def _context_text(self): #vers 1
        """Button and status line for what is selected."""
        mine, chosen = self.source_combo.currentText() == _MINE, self._chosen()
        self.use_button.setText("Use" if mine else "Import" if len(chosen) < 2 else f"Import {len(chosen)}")
        self.use_button.setEnabled(len(chosen) == 1 if mine else bool(chosen))
        text = f"{self.list.count()} themes"
        if not self._waiting and self._skipped:
            text += f", {self._skipped} without readable colours left out"
        if chosen and chosen[0]["engine"] in BORDER_ENGINES:
            text += ".  Window borders only set the title bar; the rest stays as the theme in use."
        self.status.setText(text)

    def _use(self): #vers 1
        """Select your theme, or import the desktop themes."""
        chosen = self._chosen()
        if not chosen:
            return
        if chosen[0]["engine"] == _MINE:
            key = chosen[0]["key"]
        else:
            keys = [k for k in (self._dlg._import_theme(e["theme"], self) for e in chosen) if k]
            if not keys:
                return
            key = keys[-1]
        combo = self._dlg.theme_selector_combo
        combo.setCurrentIndex(combo.findData(key))
        if chosen[0]["engine"] != _MINE:
            self.source_combo.setCurrentText(_MINE)

    def _from_path(self, folder): #vers 1
        """Import one file or folder the user picks."""
        if folder:
            path = QFileDialog.getExistingDirectory(self, "Theme Folder", str(Path.home()))
        else:
            path, _kind = QFileDialog.getOpenFileName(
                self, "Theme File", str(Path.home()),
                "Themes (*.colors colors *.kvconfig *.conf *.css gtkrc themerc metacity-theme*.xml *.emerald *.json);;All Files (*)")
        if not path:
            return
        under = self._dlg._current_theme_data()
        try:
            engine, source = guess_engine(path)
            if not engine:
                raise ValueError("not a theme App Settings can read")
            if engine == "App Settings":
                theme = json.loads(Path(source).read_text(encoding="utf-8"))
                if not isinstance(theme, dict) or not isinstance(theme.get("colors"), dict):
                    raise ValueError("no theme colours in it")
                parts_from_theme(theme)
            else:
                theme = theme_from_parts(read_theme(engine, source, parts_from_theme(under)), engine, under)
        except Exception as error:                      # shown to the user, whatever the file holds
            QMessageBox.warning(self, "Import Theme", f"{Path(path).name} could not be imported:\n{error}")
            return
        key = self._dlg._import_theme(theme, self)
        if key:
            combo = self._dlg.theme_selector_combo
            combo.setCurrentIndex(combo.findData(key))
            self.source_combo.setCurrentText(_MINE)
            self._show_source()

    def _export(self): #vers 1
        chosen = self._chosen()
        self._dlg._export_theme_data(chosen[0]["theme"] if chosen else self._dlg._current_theme_data(), self)

    def done(self, result): #vers 1
        self._timer.stop()
        super().done(result)


class AppsysGalleryMixin: #vers 1
    """Theme gallery, import and export for SettingsDialog."""

    def _show_theme_gallery(self): #vers 1
        ThemeGallery(self).exec()

    def _show_theme_import(self): #vers 1
        """Gallery opened on the themes found on this computer."""
        ThemeGallery(self, _FOUND).exec()

    def _current_theme_data(self) -> dict: #vers 1
        """Selected theme with the unsaved colour changes."""
        key = self.theme_selector_combo.currentData() or self.app_settings.current_settings.get("theme")
        theme = copy.deepcopy(self.app_settings.themes.get(key) or {"name": key})
        colors = theme["colors"] = dict(self.app_settings.get_theme_colors(key))
        for name, editor in self.color_editors.items():
            value = editor.edited_value()
            if value is not None:
                colors[name] = value
        return theme

    def _import_theme(self, theme, parent) -> str: #vers 1
        """Save an imported theme in the themes folder; its key, or '' when cancelled."""
        key = re.sub(r"[^\w-]+", "_", str(theme.get("name", "theme"))).strip("_").lower() or "theme"
        shade = "dark" if is_dark(theme["colors"].get("bg_primary", "#ffffff")) else "light"
        if shade not in key:
            key += f"_{shade}"
        if key in self.app_settings.themes:
            answer = QMessageBox.question(
                parent, "Import Theme", f"You already have a theme called {key}. Replace it?\n\nNo keeps both.",
                QMessageBox.StandardButton.Yes | QMessageBox.StandardButton.No | QMessageBox.StandardButton.Cancel,
                QMessageBox.StandardButton.No)
            if answer == QMessageBox.StandardButton.Cancel:
                return ""
            if answer == QMessageBox.StandardButton.No:
                number = 2
                while f"{key}_{number}" in self.app_settings.themes:
                    number += 1
                key = f"{key}_{number}"
                theme = {**theme, "name": f"{theme.get('name', 'Theme')} {number}"}
        if not self.app_settings.save_theme_to_file(key, theme):
            QMessageBox.warning(parent, "Import Theme", f"{key} could not be saved in the themes folder.")
            return ""
        self._refresh_themes()
        return key

    def _export_theme(self): #vers 1
        """Export the selected theme, unsaved changes included."""
        self._export_theme_data(self._current_theme_data(), self)

    def _export_theme_data(self, theme, parent): #vers 1
        """Ask which desktop and where, then write the theme."""
        name = str(theme.get("name", "Theme"))
        ask = ThemeExportDialog(name, parent)
        if ask.exec() != QDialog.DialogCode.Accepted:
            return
        target, folder = ask.target.currentData(), Path(ask.folder.text()).expanduser()
        theme, number = {**theme, "name": name}, 1
        while True:
            try:
                path = write_theme(target, theme, folder)
                break
            except FileExistsError as there:
                path = Path(str(there))
                if number == 1 and path.is_file() and QMessageBox.question(
                        parent, "Export Theme", f"{path.name} is already there. Replace it?\n\nNo saves under a new name."
                        ) == QMessageBox.StandardButton.Yes:
                    path.unlink()
                    continue
                number += 1                              # folders are never replaced
                theme = {**theme, "name": f"{name} {number}"}
            except OSError as error:
                QMessageBox.warning(parent, "Export Theme", f"Could not write the theme:\n{error}")
                return
        QMessageBox.information(parent, "Export Theme",
                                f"Saved {safe_name(theme['name'])}\n{path}\n\nSwitch it on in {TARGETS[target][2]}.")
