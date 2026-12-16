#this belongs in apps/utils/depends/appsys_demo_func.py - Version: 2
# X-Seti - December16 2026 - IMG Factory 1.6 - App Settings demo window

"""
Demo window - a sample app in real controls, showing a theme and unsaved edits live.
"""

##class AppsysDemoMixin: -
# _show_demo_window

##class DemoWindow: -
# _build_buttons
# _build_choices
# _build_header
# _build_info
# _build_inputs
# _build_menu
# _build_options
# _build_panes
# _build_tabs
# _build_titlebar
# _build_toolbar
# _chosen_options
# _column
# closeEvent
# __init__
# _preview_settings
# refresh
# _show_button_mode
# _show_sample_dialog
# showEvent
# _step
# _tb_dims
# _use_choices

import copy
import json
import random

from PyQt6.QtCore import QSize, Qt, QTimer
from PyQt6.QtGui import QIcon
from PyQt6.QtWidgets import (
    QAbstractItemView, QCheckBox, QComboBox, QDialog, QDialogButtonBox, QDockWidget, QDoubleSpinBox,
    QFormLayout, QFrame, QGridLayout, QGroupBox, QHBoxLayout, QLabel, QLineEdit, QListWidget, QMainWindow,
    QMenu, QPlainTextEdit, QProgressBar, QPushButton, QRadioButton, QSlider, QSpinBox, QSplitter,
    QStatusBar, QTableWidget, QTableWidgetItem, QTabWidget, QTextEdit, QToolBar, QToolButton, QVBoxLayout, QWidget)

from apps.methods.imgfactory_svg_icons import SVGIconFactory

_ROWS = [("player.dff", "DFF", "182 KB", "3.6.0.3", "Ready"), ("player.txd", "TXD", "1.4 MB", "3.6.0.3", "Ready"),
         ("lae_roads.col", "COL", "640 KB", "COL3", "Modified"), ("landstal.dff", "DFF", "96 KB", "3.6.0.3", "Ready"),
         ("landstal.txd", "TXD", "512 KB", "3.6.0.3", "New"), ("infernus.dff", "DFF", "104 KB", "3.6.0.3", "Ready"),
         ("gta3.ifp", "IFP", "3.1 MB", "ANP3", "Ready"), ("countrye.ipl", "IPL", "22 KB", "Binary", "Missing")]
_BUTTONS = [("Open IMG", "import", 'open_icon'), ("Import Files", "import", 'import_icon'),
            ("Export Selected", "export", 'export_icon'), ("Remove Entry", "remove", 'delete_icon'),
            ("Convert Format", "convert", 'convert_icon'), ("Save Archive", None, 'save_icon')]
_TOOLS = [("Open", 'open_icon'), ("Save", 'save_icon'), None, ("Undo", 'undo_icon'), ("Copy", 'copy_icon'),
          None, ("Zoom In", 'zoom_in_icon'), ("Zoom Out", 'zoom_out_icon'), ("Fit", 'fit_icon')]

# Display options: label, setting, its drop-down in the settings dialog, values by row (None: item data)
_OPTIONS = [("UI style", "ui_style", 'style_preset_combo', None),
            ("Buttons", "button_style", '_btn_style_combo', None),
            ("Button content", "button_display_mode", 'button_display_combo', ["both", "icons", "text", "auto"]),
            ("Panel effect", "panel_effect_type", '_panel_effect_combo', ["none", "fill", "gradient", "pattern"]),
            ("Progress bar", "progressbar_style", '_pb_style_combo', None),
            ("Splitter", "handle_style", 'handle_style_combo', ["line", "gradient", "dots", "invisible"])]


class DemoWindow(QWidget): #vers 1
    """Follows the settings dialog, or shows any other theme."""

    def __init__(self, dialog): #vers 1
        super().__init__(dialog, Qt.WindowType.Window)
        self._dlg = dialog
        self._shown = None                              # what is on screen now
        self._icons = []                                # (widget, icon name)
        self.setWindowTitle("App Settings - Demo Window")
        self.resize(1280, 780)
        outer = QVBoxLayout(self)
        outer.setContentsMargins(0, 0, 0, 0)
        page = QWidget()                                # covers the window: desktop styles can't show through
        page.setAttribute(Qt.WidgetAttribute.WA_StyledBackground)
        outer.addWidget(page)
        layout = QVBoxLayout(page)
        layout.setContentsMargins(6, 6, 6, 0)
        layout.setSpacing(5)
        layout.addWidget(self._build_header())
        layout.addWidget(self._build_options())
        layout.addWidget(self._build_titlebar())
        layout.addWidget(self._build_toolbar())
        split = QSplitter(Qt.Orientation.Horizontal)    # plain one: shows the Splitter option
        split.addWidget(self._column(self._build_buttons(), self._build_inputs()))
        split.addWidget(self._column(self._build_choices(), self._build_tabs(), self._build_info()))
        split.addWidget(self._build_panes())
        split.setSizes([330, 330, 560])
        layout.addWidget(split, 1)
        self.status = QStatusBar()
        self.status.setSizeGripEnabled(False)
        layout.addWidget(self.status)
        self._timer = QTimer(self, interval=300)        # edits on every tab show here
        self._timer.timeout.connect(self.refresh)

    # - Sample window

    def _build_header(self) -> QWidget: #vers 1
        """Which theme to show."""
        row = QWidget()
        layout = QHBoxLayout(row)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(QLabel("Show:"))
        self.theme_combo = QComboBox()
        self.theme_combo.addItem("Selected theme, with your changes", None)
        themes = self._dlg.app_settings.themes
        for key in sorted(themes, key=lambda k: str(themes[k].get("name", k)).lower()):
            self.theme_combo.addItem(str(themes[key].get("name", key)), key)
        self.theme_combo.currentIndexChanged.connect(lambda _i: self.refresh())
        layout.addWidget(self.theme_combo, 1)
        for text, tip, slot in (("Previous", "Theme before this one", lambda: self._step(-1)),
                                ("Next", "Theme after this one", lambda: self._step(1)),
                                ("Random", "Any theme", lambda: self._step(0))):
            button = QPushButton(text)
            button.setToolTip(tip)
            button.clicked.connect(lambda _c=False, s=slot: s())
            layout.addWidget(button)
        self.use_button = QPushButton("Use This")
        self.use_button.setToolTip("Put this theme and these options into App Settings; Apply or OK there keeps them")
        self.use_button.clicked.connect(lambda _c=False: self._use_choices())
        layout.addWidget(self.use_button)
        return row

    def _build_options(self) -> QWidget: #vers 1
        """UI display options to try; each starts as set in App Settings."""
        row = QWidget()
        grid = QGridLayout(row)
        grid.setContentsMargins(0, 0, 0, 0)
        self.option_combos = {}
        for col, (label, key, source, values) in enumerate(_OPTIONS):
            combo = QComboBox()
            combo.addItem("As set", None)
            known = getattr(self._dlg, source)
            for i in range(known.count()):
                combo.addItem(known.itemText(i), values[i] if values else known.itemData(i))
            combo.setMinimumContentsLength(10)
            combo.setSizeAdjustPolicy(QComboBox.SizeAdjustPolicy.AdjustToMinimumContentsLengthWithIcon)
            combo.currentIndexChanged.connect(lambda _i: self.refresh())
            self.option_combos[key] = combo
            grid.addWidget(QLabel(label + ":"), 0, col)
            grid.addWidget(combo, 1, col)
            grid.setColumnStretch(col, 1)
        self.bevel_check = QCheckBox("Bevels")
        self.bevel_check.setToolTip("Raised buttons and sunken fields")
        self.bevel_check.setChecked(self._dlg.style_bevels_check.isChecked())
        self.bevel_check.toggled.connect(lambda _on: self.refresh())
        self._dlg.style_bevels_check.toggled.connect(self.bevel_check.setChecked)
        grid.addWidget(self.bevel_check, 1, len(_OPTIONS))
        return row

    def _build_menu(self, parent) -> QMenu: #vers 1
        """Sample menu with a sub-menu, tick and disabled entry."""
        menu = QMenu(parent)
        for text in ("Open IMG...", "Save Archive", "Export Selected..."):
            menu.addAction(text)
        menu.addSeparator()
        sub = menu.addMenu("Recent Files")
        for text in ("gta3.img", "gta_int.img", "player.img"):
            sub.addAction(text)
        tick = menu.addAction("Show status bar")
        tick.setCheckable(True)
        tick.setChecked(True)
        menu.addAction("Not available").setEnabled(False)
        return menu

    def _build_titlebar(self) -> QFrame: #vers 1
        """Workshop style title bar."""
        bar = QFrame()
        bar.setObjectName("titlebar")
        bar.setFrameStyle(QFrame.Shape.StyledPanel)
        self.toolbar = bar                              # names the Amiga title bar code looks for
        self.titlebar_layout = layout = QHBoxLayout(bar)
        layout.setContentsMargins(5, 5, 5, 5)
        self.menu_button = QToolButton()
        self.menu_button.setText("Menu")
        self.menu_button.setToolButtonStyle(Qt.ToolButtonStyle.ToolButtonTextBesideIcon)
        self.menu_button.setPopupMode(QToolButton.ToolButtonPopupMode.InstantPopup)
        self.menu_button.setMenu(self._build_menu(self.menu_button))
        self._icons.append((self.menu_button, 'menu_m_icon'))
        layout.addWidget(self.menu_button)
        settings = QPushButton("Settings")
        self._icons.append((settings, 'settings_icon'))
        layout.addWidget(settings)
        layout.addStretch()
        title = QLabel("Sample Workshop")
        title.setFont(self._dlg.title_font)
        layout.addWidget(title)
        layout.addStretch()
        for attr, icon in (('info_btn', 'info_icon'), ('minimize_btn', 'minimize_icon'),
                           ('maximize_btn', 'maximize_icon'), ('close_btn', 'close_icon')):
            button = QPushButton()
            button.setFixedSize(*self._tb_dims())
            setattr(self, attr, button)
            self._icons.append((button, icon))
            layout.addWidget(button)
        return bar

    def _tb_dims(self) -> tuple: #vers 1
        """Title bar button size."""
        return 32, 30

    def _build_toolbar(self) -> QToolBar: #vers 1
        """Ribbon: normal, pressed and disabled buttons."""
        bar = QToolBar("Sample Ribbon")
        bar.setIconSize(QSize(20, 20))
        for entry in _TOOLS:
            if entry is None:
                bar.addSeparator()
                continue
            action = bar.addAction(entry[0])
            self._icons.append((action, entry[1]))
        for name, icon, checked, enabled in (("Pressed", 'check_icon', True, True), ("Disabled", 'paste_icon', False, False)):
            action = bar.addAction(name)
            action.setCheckable(checked)
            action.setChecked(checked)
            action.setEnabled(enabled)
            self._icons.append((action, icon))
        bar.addSeparator()
        size = QSpinBox()
        size.setRange(1, 64)
        size.setValue(8)
        size.setPrefix("Size ")
        bar.addWidget(size)
        return bar

    def _column(self, *groups) -> QWidget: #vers 1
        """Groups under each other."""
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.setContentsMargins(0, 0, 0, 0)
        for group in groups:
            layout.addWidget(group)
        layout.addStretch()
        return page

    def _build_buttons(self) -> QGroupBox: #vers 1
        """Action, disabled, pressed and drop-down buttons."""
        box = QGroupBox("Buttons")
        grid = QGridLayout(box)
        for i, (text, kind, icon) in enumerate(_BUTTONS):
            button = QPushButton(text)
            if kind:
                button.setProperty("action-type", kind)
            self._icons.append((button, icon))
            grid.addWidget(button, i // 2, i % 2)
        pressed = QPushButton("Pressed")
        pressed.setCheckable(True)
        pressed.setChecked(True)
        grid.addWidget(pressed, 3, 0)
        off = QPushButton("Disabled")
        off.setEnabled(False)
        grid.addWidget(off, 3, 1)
        drop = QPushButton("Drop-down")
        drop.setMenu(self._build_menu(drop))
        grid.addWidget(drop, 4, 0)
        popup = QPushButton("Sample Dialog...")
        popup.clicked.connect(lambda _c=False: self._show_sample_dialog())
        grid.addWidget(popup, 4, 1)
        return box

    def _build_inputs(self) -> QGroupBox: #vers 1
        """Every kind of input box."""
        box = QGroupBox("Input Boxes")
        form = QFormLayout(box)
        form.addRow("Text:", QLineEdit("gta3.img"))
        search = QLineEdit()
        search.setPlaceholderText("Search files...")
        form.addRow("Search:", search)
        off = QLineEdit("Not editable")
        off.setEnabled(False)
        form.addRow("Disabled:", off)
        combo = QComboBox()
        combo.addItems(["San Andreas", "Vice City", "GTA III", "SOL"])
        form.addRow("Game:", combo)
        path = QComboBox()
        path.setEditable(True)
        path.addItems(["models/gta3.img", "models/gta_int.img"])
        form.addRow("Path:", path)
        row = QHBoxLayout()
        whole = QSpinBox()
        whole.setRange(0, 4096)
        whole.setValue(512)
        row.addWidget(whole)
        part = QDoubleSpinBox()
        part.setSingleStep(0.1)
        part.setValue(1.5)
        row.addWidget(part)
        form.addRow("Numbers:", row)
        notes = QPlainTextEdit("Several lines of text.\nType here to try it.")
        notes.setFixedHeight(64)
        form.addRow("Notes:", notes)
        return box

    def _build_choices(self) -> QGroupBox: #vers 1
        """Ticks, choices, slider and progress."""
        box = QGroupBox("Choices and Sliders")
        form = QFormLayout(box)
        row = QHBoxLayout()
        for text, on, enabled in (("On", True, True), ("Off", False, True), ("Disabled", True, False)):
            check = QCheckBox(text)
            check.setChecked(on)
            check.setEnabled(enabled)
            row.addWidget(check)
        form.addRow("Ticks:", row)
        row = QHBoxLayout()
        for text, on in (("Wireframe", True), ("Solid", False)):
            radio = QRadioButton(text)
            radio.setChecked(on)
            row.addWidget(radio)
        form.addRow("Choice:", row)
        self.progress = progress = QProgressBar()
        progress.setValue(60)
        slider = QSlider(Qt.Orientation.Horizontal)
        slider.setRange(0, 100)
        slider.setValue(60)
        slider.valueChanged.connect(progress.setValue)
        form.addRow("Slider:", slider)
        form.addRow("Progress:", progress)
        return box

    def _build_tabs(self) -> QTabWidget: #vers 1
        """Tabs: selected, others and disabled."""
        tabs = QTabWidget()
        for text in ("Selected", "Second", "Disabled"):
            page = QWidget()
            layout = QVBoxLayout(page)
            layout.addWidget(QLabel("Normal text on a tab page."))
            link = QLabel('<a href="#">A link</a>')
            layout.addWidget(link)
            tabs.addTab(page, text)
        tabs.setTabEnabled(2, False)
        return tabs

    def _build_info(self) -> QGroupBox: #vers 1
        """Name, description and author of the theme."""
        box = QGroupBox("Theme Info")
        layout = QVBoxLayout(box)
        self.info_label = QLabel()
        self.info_label.setWordWrap(True)
        self.info_label.setTextFormat(Qt.TextFormat.PlainText)
        layout.addWidget(self.info_label)
        return box

    def _build_panes(self) -> QMainWindow: #vers 1
        """Workshop panes: file list, entries table and log, with their dividers."""
        window = QMainWindow()
        window.setWindowFlags(Qt.WindowType.Widget)
        table = QTableWidget(len(_ROWS), 5)
        table.setHorizontalHeaderLabels(["Filename", "Type", "Size", "Version", "Status"])
        for r, values in enumerate(_ROWS):
            for c, value in enumerate(values):
                table.setItem(r, c, QTableWidgetItem(value))
        table.setAlternatingRowColors(True)
        table.setSelectionBehavior(QAbstractItemView.SelectionBehavior.SelectRows)
        table.setEditTriggers(QAbstractItemView.EditTrigger.NoEditTriggers)
        table.verticalHeader().setVisible(False)
        table.horizontalHeader().setStretchLastSection(True)
        table.setColumnWidth(0, 150)
        table.selectRow(2)
        window.setCentralWidget(table)
        names = QListWidget()
        names.setAlternatingRowColors(True)
        names.addItems([f"{name}   ({size})" for name, _t, size, _v, _s in _ROWS * 4])   # long: shows the scroll bar
        names.setCurrentRow(1)
        log = QTextEdit()
        log.setReadOnly(True)
        log.setPlainText("Opened sample_archive.img (150 MB)\nEntries loaded: 1,247 files\nExported player.txd\n"
                         "Warning: countrye.ipl is missing\nReady")
        for title, widget, area in (("Files", names, Qt.DockWidgetArea.TopDockWidgetArea),
                                    ("Activity Log", log, Qt.DockWidgetArea.BottomDockWidgetArea)):
            dock = QDockWidget(title)
            dock.setObjectName(f"demo_{title}")
            dock.setWidget(widget)
            window.addDockWidget(area, dock)
            window.resizeDocks([dock], [150], Qt.Orientation.Vertical)
        return window

    def _show_sample_dialog(self): #vers 1
        """Small dialog in the theme's dialog colours."""
        dialog = QDialog(self)
        dialog.setWindowTitle("Sample Dialog")
        layout = QVBoxLayout(dialog)
        layout.addWidget(QLabel("Remove 3 entries from sample_archive.img?"))
        layout.addWidget(QCheckBox("Make a backup first"))
        buttons = QDialogButtonBox(QDialogButtonBox.StandardButton.Yes | QDialogButtonBox.StandardButton.No)
        buttons.accepted.connect(dialog.accept)
        buttons.rejected.connect(dialog.reject)
        layout.addWidget(buttons)
        dialog.exec()

    # - Theme

    def _step(self, step): #vers 1
        """Previous / next theme; 0 is random."""
        count = self.theme_combo.count()
        row = self.theme_combo.currentIndex()
        if step:
            row = (row - 1 + step) % (count - 1) + 1 if row else (1 if step > 0 else count - 1)
        else:
            row = random.choice([i for i in range(1, count) if i != row])
        self.theme_combo.setCurrentIndex(row)

    def _use_choices(self): #vers 1
        """Pass the shown theme and options to App Settings."""
        dialog, chosen = self._dlg, self._chosen_options()
        theme, bevels = self.theme_combo.currentData(), self.bevel_check.isChecked()
        for _label, key, source, values in _OPTIONS:
            if key in chosen:
                combo = getattr(dialog, source)
                combo.setCurrentIndex(values.index(chosen[key]) if values else combo.findData(chosen[key]))
                self.option_combos[key].setCurrentIndex(0)
        dialog.style_bevels_check.setChecked(bevels)
        if theme is not None:
            dialog.theme_selector_combo.setCurrentIndex(dialog.theme_selector_combo.findData(theme))
            self.theme_combo.setCurrentIndex(0)
        self.refresh()

    def _chosen_options(self) -> dict: #vers 1
        """Options changed here, by setting name."""
        return {key: combo.currentData() for key, combo in self.option_combos.items()
                if combo.currentData() is not None}

    def _preview_settings(self) -> tuple: #vers 1
        """(stand-in AppSettings, theme); the real settings are not touched."""
        from apps.methods.ui_style import AMIGA_THEME
        from apps.utils.app_settings_system import THEME_EFFECT_KEYS
        real, key = self._dlg.app_settings, self.theme_combo.currentData()
        current = dict(real.current_settings)
        current.update(self._dlg._get_dialog_settings())     # ticks and options not applied yet
        chosen = self._chosen_options()
        if key is None and chosen.get("ui_style") == "amiga" and AMIGA_THEME in real.themes:
            key = AMIGA_THEME                           # the preset brings its own theme
        if key is None:
            key = self._dlg.theme_selector_combo.currentData() or current.get("theme")
            colors = dict(real.get_theme_colors(key))
            for name, editor in self._dlg.color_editors.items():
                value = editor.edited_value()
                if value is not None:
                    colors[name] = value
        else:
            colors = dict(real.get_theme_colors(key))
            theme = real.themes.get(key, {})
            current.update({k: theme[k] for k in THEME_EFFECT_KEYS if k in theme})
        current.update(chosen)
        if "ui_style" in chosen:
            current["ui_amiga_titlebar"] = chosen["ui_style"] == "amiga"
        current["ui_bevels"] = self.bevel_check.isChecked() or chosen.get("ui_style") == "amiga"
        current["theme"] = key
        stand_in = copy.copy(real)
        stand_in.current_settings = current
        stand_in.get_theme_colors = lambda _name=None: colors
        return stand_in, real.themes.get(key, {"name": key})

    def _show_button_mode(self, mode, color): #vers 1
        """Icons, text or both on the buttons; title bar gadgets and ribbon keep their icons."""
        for widget, name in self._icons:
            icon = getattr(SVGIconFactory, name)(20, color)
            if isinstance(widget, QPushButton) and (widget.text() or widget.property("label")):
                if not widget.property("label"):
                    widget.setProperty("label", widget.text())
                widget.setText("" if mode == "icons" else widget.property("label"))
                widget.setToolTip(widget.property("label"))
                if mode == "text":
                    icon = QIcon()
            widget.setIcon(icon)

    def refresh(self): #vers 2
        """Restyle this window when the theme or a setting changed."""
        from apps.methods.app_fonts import font_qss, global_fonts
        from apps.methods.ui_style import apply_amiga_gadget_icons, apply_amiga_titlebar
        from apps.utils.app_settings_system import apply_panel_effects
        stand_in, theme = self._preview_settings()
        own = self.theme_combo.currentData() is None
        self.use_button.setEnabled(not own or bool(self._chosen_options())
                                   or self.bevel_check.isChecked() != self._dlg.style_bevels_check.isChecked())
        colors = stand_in.get_theme_colors()
        now = json.dumps([colors, stand_in.current_settings], sort_keys=True, default=str)
        if now == self._shown:
            return
        self._shown = now
        palette = stand_in.palette_for(colors)
        self.setPalette(palette)
        self.setStyleSheet(stand_in.stylesheet_for(colors) + font_qss(global_fonts(stand_in.current_settings)))
        QTimer.singleShot(0, lambda: self.progress.setPalette(palette))   # after the stylesheet has settled
        apply_panel_effects(self, stand_in)
        self._show_button_mode(stand_in.current_settings.get("button_display_mode", "both"),
                               colors.get("text_primary"))
        self.app_settings = stand_in                    # read by the Amiga title bar code
        apply_amiga_titlebar(self)
        apply_amiga_gadget_icons(self)
        edited = len(getattr(self._dlg, '_modified_colors', {})) if own else 0
        name = str(theme.get("name", "Theme"))
        self.info_label.setText("\n".join(str(line) for line in (
            name, theme.get("description", ""), f"Category: {theme.get('category', 'Standard')}",
            f"Author: {theme.get('author', 'Unknown')}", f"Themes available: {self.theme_combo.count() - 1}") if line))
        self.status.showMessage(name + (f"   {edited} colour(s) changed, not saved" if edited else ""))

    def showEvent(self, event): #vers 1
        super().showEvent(event)
        self.refresh()
        self._timer.start()

    def closeEvent(self, event): #vers 1
        self._timer.stop()
        super().closeEvent(event)


class AppsysDemoMixin: #vers 1
    """Demo Window button for SettingsDialog."""

    def _show_demo_window(self): #vers 1
        """Open the demo, or bring it to the front."""
        if getattr(self, '_demo_window', None) is None:
            self._demo_window = DemoWindow(self)
        self._demo_window.show()
        self._demo_window.raise_()
        self._demo_window.activateWindow()
