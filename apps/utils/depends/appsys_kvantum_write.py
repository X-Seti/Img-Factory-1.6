#this belongs in apps/utils/depends/appsys_kvantum_write.py - Version: 1
# X-Seti - December16 2026 - IMG Factory 1.6 - App Settings write Kvantum themes

"""
Kvantum theme from theme colours: a plain flat set of controls drawn here as SVG, and its settings file.

Kvantum looks up drawings by name: <control>-<state> is the inside, with -top, -left, -topleft ... as its edges.
"""

##Methods list -
# write_kvantum
# _config
# _drawing

##class _Sheet: -
# __init__
# arrow
# box
# place
# shape
# svg

from pathlib import Path

from apps.utils.depends.appsys_theme_read import is_dark, mix

FRAME = 4                                                # edge width, also the corner radius
STATES = ("normal", "focused", "pressed", "toggled")


class _Sheet: #vers 1
    """SVG page; every drawing gets its own free space."""

    def __init__(self): #vers 1
        self._parts, self._x, self._y = [], 10, 10

    def place(self, name, width, height, inner) -> None: #vers 1
        """Add a drawing called name; inner is SVG with its corner at 0,0."""
        if self._x + width > 1180:
            self._x, self._y = 10, self._y + 60
        self._parts.append(f'<g id="{name}" transform="translate({self._x},{self._y})">{inner}</g>')
        self._x += width + 8

    def shape(self, name, size, inner) -> None: #vers 1
        """Icon with a see-through square, so it keeps its size."""
        self.place(name, size, size, f'<rect width="{size}" height="{size}" fill="#000000" fill-opacity="0"/>{inner}')

    def box(self, name, fill, line="", round_corners=True) -> None: #vers 1
        """Inside, four edges and four corners of one control state; line '' draws no outline."""
        f, line = FRAME, line or fill

        def rect(x, y, w, h, color): #vers 1
            return f'<rect x="{x}" y="{y}" width="{w}" height="{h}" fill="{color}"/>'
        self.place(name, 24, 24, rect(0, 0, 24, 24, fill))
        # outline and fill never overlap: disabled controls are drawn see-through
        edges = {"top": (24, f, (0, 0, 24, 1), (0, 1, 24, f - 1)), "bottom": (24, f, (0, f - 1, 24, 1), (0, 0, 24, f - 1)),
                 "left": (f, 24, (0, 0, 1, 24), (1, 0, f - 1, 24)), "right": (f, 24, (f - 1, 0, 1, 24), (0, 0, f - 1, 24))}
        for side, (w, h, outline, inside) in edges.items():
            self.place(f"{name}-{side}", w, h, rect(*outline, line) + rect(*inside, fill))
        for corner, (cx, cy) in {"topleft": (f, f), "topright": (0, f), "bottomleft": (f, 0), "bottomright": (0, 0)}.items():
            turn = int(bool(cx) == bool(cy))

            def ends(r): #vers 1
                return f"{cx - r if cx else r},{cy}", f"{cx},{cy - r if cy else r}"
            (a, b), (c, d) = ends(f), ends(f - 1)
            if round_corners:
                inner = (f'<path d="M{a} A{f},{f} 0 0 {turn} {b} L{d} A{f - 1},{f - 1} 0 0 {1 - turn} {c} Z" fill="{line}"/>'
                         f'<path d="M{c} A{f - 1},{f - 1} 0 0 {turn} {d} L{cx},{cy} Z" fill="{fill}"/>')
            else:
                x, y = (0 if cx else f - 1), (0 if cy else f - 1)
                inner = (rect(x, 0, 1, f, line) + rect(1 if cx else 0, y, f - 1, 1, line)
                         + rect(1 if cx else 0, 1 if cy else 0, f - 1, f - 1, fill))
            self.place(f"{name}-{corner}", f, f, inner)

    def arrow(self, name, kind, color) -> None: #vers 1
        points = {"down": "M2,5 L8,11 L14,5", "up": "M2,11 L8,5 L14,11", "left": "M11,2 L5,8 L11,14",
                  "right": "M5,2 L11,8 L5,14", "plus": "M8,3 V13 M3,8 H13", "minus": "M3,8 H13"}[kind]
        self.shape(name, 16, f'<path d="{points}" fill="none" stroke="{color}" stroke-width="2"/>')

    def svg(self) -> str: #vers 1
        height = self._y + 60
        return (f'<?xml version="1.0" encoding="UTF-8"?>\n<svg xmlns="http://www.w3.org/2000/svg" width="1200" '
                f'height="{height}" viewBox="0 0 1200 {height}">\n' + "\n".join(self._parts) + "\n</svg>\n")


def _drawing(p) -> str: #vers 1
    """Every control, in the theme's colours."""
    sheet = _Sheet()
    line, accent = p["border"], p["accent"]
    tick = "#000000" if not is_dark(accent) else "#ffffff"
    button = {"normal": (p["button"], line), "focused": (p["button_hover"], accent),
              "pressed": (p["button_pressed"], accent), "toggled": (p["button_pressed"], accent)}
    flat = {state: (p["highlight"] if state != "focused" else mix(p["highlight"], p["base"], 0.35), "")
            for state in STATES[1:]}
    tabs = {"normal": (mix(p["window"], p["base"], 0.5), line), "focused": (p["button_hover"], line),
            "toggled": (p["window"], accent)}
    looks = {
        "button": button, "tbutton": button, "header": {s: button[s] for s in STATES}, "tab": tabs, "floating-tab": tabs,
        "lineedit": {"normal": (p["base"], line), "focused": (p["base"], accent)},
        "common": {"normal": (p["base"], line), "focused": (p["base"], accent)},
        "group": {"normal": (p["window"], line)}, "dock": {"normal": (p["window"], line)},
        "tabframe": {"normal": (p["window"], line)}, "toolbar": {"normal": (p["toolbar"], p["toolbar"])},
        "menubar": {"normal": (p["toolbar"], "")}, "menu": {"normal": (p["menu"], line)},
        "tooltip": {"normal": (p["tooltip"], line)}, "menuitem": flat, "menubaritem": flat, "itemview": flat,
        "progress": {"normal": (p["base"], line)},
        "progress-pattern": {"normal": (p["highlight"], ""), "disabled": (p["disabled"], "")},
        "slider": {"normal": (line, ""), "toggled": (accent, "")},
        "scrollbarslider": {"normal": (line, ""), "focused": (mix(accent, line, 0.5), ""), "pressed": (accent, "")},
        "scrollbargroove": {"normal": (p["base"], "")}, "ss": {"normal": (line, ""), "focused": (accent, ""), "pressed": (accent, "")},
        "splitter": {"normal": (p["window"], ""), "focused": (mix(accent, p["window"], 0.4), ""), "pressed": (accent, "")},
        "titlebar": {"normal": (mix(p["title"], p["window"], 0.5), ""), "focused": (p["title"], "")}}
    square = ("menubar", "toolbar", "itemview", "header", "splitter", "titlebar", "scrollbargroove", "dock")
    for control, states in looks.items():
        for state, (fill, edge) in states.items():
            sheet.box(f"{control}-{state}", fill, edge, control not in square)
    for side in ("top", "bottom", "left", "right", "topleft", "topright", "bottomleft", "bottomright"):
        w, h = (6, 24) if side in ("left", "right") else (24, 6) if side in ("top", "bottom") else (6, 6)
        for control in ("menu", "tooltip"):
            sheet.place(f"{control}-shadow-{side}", w, h,
                        f'<rect width="{w}" height="{h}" fill="#000000" fill-opacity="0.12"/>')
    arrows = {"normal": p["window_text"], "focused": accent, "pressed": p["button_text"], "toggled": p["button_text"]}
    for kind in ("down", "up", "left", "right", "plus", "minus"):
        for state, color in arrows.items():
            sheet.arrow(f"arrow-{kind}-{state}", kind, color)
    for state in STATES[1:]:
        for kind in ("left", "right"):
            sheet.arrow(f"menuitem-{kind}-{state}", kind, p["highlight_text"])
    for kind in ("left", "right"):
        sheet.arrow(f"menuitem-{kind}-normal", kind, p["window_text"])
    marks = {"checked": '<path d="M4,8.5 L7,11.5 L12.5,5" fill="none" stroke="{c}" stroke-width="2"/>',
             "tristate": '<rect x="4" y="7" width="8" height="2" fill="{c}"/>', "": ""}
    for state, edge in (("normal", line), ("focused", accent), ("pressed", accent)):
        for mark, drawn in marks.items():
            fill = accent if mark else p["base"]
            name = f"-{mark}-{state}" if mark else f"-{state}"
            body = (f'<rect x="0.5" y="0.5" width="15" height="15" rx="3" fill="{fill}" stroke="{accent if mark else edge}"/>'
                    + drawn.format(c=tick))
            sheet.shape("checkbox" + name, 16, body)
            sheet.shape("menuitem-checkbox" + name, 16, body)
            if mark != "tristate":
                body = (f'<circle cx="8" cy="8" r="7.5" fill="{fill}" stroke="{accent if mark else edge}"/>'
                        + (f'<circle cx="8" cy="8" r="3.5" fill="{tick}"/>' if mark else ""))
                sheet.shape("radio" + name, 16, body)
                sheet.shape("menuitem-radio" + name, 16, body)
    for state, fill, edge in (("normal", p["button"], p["window_text"]), ("focused", p["button_hover"], accent),
                              ("pressed", p["button_pressed"], accent), ("disabled", p["button"], p["disabled"])):
        sheet.shape(f"slidercursor-{state}", 16, f'<circle cx="8" cy="8" r="6.5" fill="{fill}" stroke="{edge}" stroke-width="1.5"/>')
    dots = "".join(f'<circle cx="{x}" cy="8" r="1" fill="{line}"/>' for x in (3, 8, 13))
    for state in STATES[:3]:
        sheet.shape(f"splitter-grip-{state}", 16, dots)
        sheet.shape(f"resize-grip-{state}", 16, f'<path d="M14,4 L4,14 M14,9 L9,14" stroke="{line}" stroke-width="1.5" fill="none"/>')
        sheet.shape(f"grip-{state}", 16, "")
    sheet.place("header-separator", 1, 24, f'<rect width="1" height="24" fill="{line}"/>')
    sheet.place("toolbar-separator", 1, 24, f'<rect width="1" height="24" fill="{line}"/>')
    sheet.place("toolbar-handle", 5, 24, "".join(f'<rect x="2" y="{y}" width="1" height="2" fill="{line}"/>' for y in (7, 11, 15)))
    sheet.place("menuitem-separator", 24, 5, '<rect width="24" height="5" fill="#000000" fill-opacity="0"/>'
                                             f'<rect y="2" width="24" height="1" fill="{line}"/>')
    sheet.place("menuitem-tearoff-normal", 24, 2, f'<rect width="24" height="2" fill="{line}"/>')
    sheet.place("tab-tear", 4, 24, f'<rect width="1" height="24" fill="{line}"/>')
    sheet.shape("dial", 48, f'<circle cx="24" cy="24" r="22" fill="{p["button"]}" stroke="{line}"/>')
    sheet.shape("dial-handle", 8, f'<circle cx="4" cy="4" r="3" fill="{accent}"/>')
    sheet.shape("dial-notches", 48, f'<circle cx="24" cy="24" r="23" fill="none" stroke="{line}" stroke-dasharray="1 5"/>')
    for name, path in (("close", "M4,4 L12,12 M12,4 L4,12"), ("minimize", "M4,11 H12"), ("maximize", "M4,4 H12 V12 H4 Z"),
                       ("restore", "M4,6 H10 V12 H4 Z M6,6 V4 H12 V10 H10"), ("shade", "M4,4 H12"), ("menu", "M4,5 H12 M4,8 H12 M4,11 H12")):
        for state in STATES[:3]:
            sheet.shape(f"mdi-{name}-{state}", 16, f'<path d="{path}" fill="none" stroke="{p["title_text"]}" stroke-width="1.5"/>')
    return sheet.svg()


def _config(p) -> str: #vers 1
    """Settings file: sizes, colours, and which drawing each control uses."""
    ink, pick = p["window_text"], p["highlight_text"]
    general = {"author": "App Settings", "comment": "Exported from App Settings", "x11drag": "menubar_and_primary_toolbar",
               "alt_mnemonic": "true", "left_tabs": "false", "attach_active_tab": "false", "composite": "true",
               "menu_shadow_depth": 6, "tooltip_shadow_depth": 6, "spread_menuitems": "true", "scroll_width": 12,
               "scroll_min_extent": 40, "scroll_arrows": "false", "combo_as_lineedit": "false", "combo_menu": "true",
               "splitter_width": 7, "slider_width": 4, "slider_handle_width": 16, "slider_handle_length": 16, "check_size": 16,
               "progressbar_thickness": 16, "toolbar_icon_size": 22, "menubar_mouse_tracking": "true", "animate_states": "false",
               "transient_scrollbar": "false", "translucent_windows": "false", "blurring": "false", "layout_spacing": 4,
               "layout_margin": 6, "dark_titlebar": str(is_dark(p["title"])).lower()}
    colors = {"window.color": "window", "inactive.window.color": "window", "base.color": "base", "inactive.base.color": "base",
              "alt.base.color": "base_alt", "inactive.alt.base.color": "base_alt", "button.color": "button",
              "highlight.color": "highlight", "inactive.highlight.color": "highlight", "tooltip.base.color": "tooltip",
              "text.color": "text", "window.text.color": "window_text", "button.text.color": "button_text",
              "disabled.text.color": "disabled", "tooltip.text.color": "tooltip_text", "highlight.text.color": "highlight_text",
              "link.color": "link"}
    palette = {key: p[part] for key, part in colors.items()}
    palette.update({"light.color": mix("#ffffff", p["button"], 0.25), "mid.light.color": mix("#ffffff", p["button"], 0.12),
                    "dark.color": mix("#000000", p["button"], 0.45), "mid.color": mix("#000000", p["button"], 0.2),
                    "link.visited.color": mix(p["link"], p["bad"], 0.6),
                    "progress.indicator.text.color": pick})

    def control(element, frame=FRAME, interior=True, indicator="arrow", **more): #vers 1
        rows = {"inherits": "PanelButtonCommand", "frame": str(bool(frame)).lower(), "interior": str(interior).lower(),
                "frame.element": element, "interior.element": element, "indicator.element": indicator}
        rows.update({f"frame.{side}": frame for side in ("top", "bottom", "left", "right")})
        rows.update({key.replace("_", "."): value for key, value in more.items()})
        return rows
    small = {f"text_margin_{side}": 2 for side in ("top", "bottom", "left", "right")}
    wide = {"text_margin_top": 2, "text_margin_bottom": 2, "text_margin_left": 6, "text_margin_right": 6}
    chosen = {"text_focus_color": ink, "text_press_color": pick, "text_toggle_color": pick}
    base = control("button", indicator_size=9, text_normal_color=p["button_text"], text_focus_color=p["button_text"],
                   text_press_color=p["button_text"], text_toggle_color=p["button_text"], text_disabled_color=p["disabled"],
                   text_shadow=0, text_margin=1, text_iconspacing=4, **wide)
    del base["inherits"]
    sections = {
        "%General": general, "GeneralColors": palette, "Hacks": {"respect_darkness": "true"}, "PanelButtonCommand": base,
        "PanelButtonTool": control("tbutton", **small), "ToolbarButton": control("tbutton", **small),
        "Dock": control("dock", 0, False), "DockTitle": control("dock", 0, False, text_normal_color=ink, text_focus_color=ink, text_bold="true"),
        "IndicatorSpinBox": control("button", indicator_size=9), "RadioButton": control("radio", 0, text_normal_color=ink, text_focus_color=ink),
        "CheckBox": control("checkbox", 0, text_normal_color=ink, text_focus_color=ink), "GenericFrame": control("common", interior=False),
        "LineEdit": control("lineedit", **small), "ComboBox": control("button"), "DropDownButton": control("button", indicator="arrow-down"),
        "IndicatorArrow": {"indicator.element": "arrow", "indicator.size": 9}, "ToolboxTab": control("button"),
        "Tab": control("tab", text_normal_color=ink, text_focus_color=ink, text_press_color=ink, text_toggle_color=ink,
                       text_margin_left=8, text_margin_right=8, text_margin_top=3, text_margin_bottom=3),
        "TabFrame": control("tabframe"), "TabBarFrame": control("tabframe", 0, False),
        "TreeExpander": control("arrow", 0, False, indicator_size=9), "HeaderSection": control("header", 1, text_margin_top=3, text_margin_bottom=3),
        "SizeGrip": control("resize-grip", 0, False, indicator="resize-grip", indicator_size=13),
        "Toolbar": control("toolbar", indicator="toolbar", indicator_size=5, text_margin=0, text_normal_color=ink, text_focus_color=ink),
        "MenuBar": control("menubar", 0, text_normal_color=ink), "Slider": control("slider", 2), "SliderCursor": control("slidercursor", 0),
        "Progressbar": control("progress", 3, text_margin=0, text_normal_color=ink, text_focus_color=ink, text_press_color=pick,
                               text_toggle_color=pick, text_bold="false"),
        "ProgressbarContents": control("progress-pattern", 3), "ItemView": control("itemview", 0, text_normal_color=p["text"],
                                                                                 **{**chosen, "text_focus_color": p["text"]}, **small),
        "Splitter": control("splitter", 0, indicator="splitter-grip", indicator_size=16), "Scrollbar": control("scrollbargroove", 0, indicator_size=8),
        "ScrollbarSlider": control("scrollbarslider", 3, indicator="grip", indicator_size=13), "ScrollbarGroove": control("scrollbargroove", 0),
        "ScrollbarTransientSlider": control("ss", 3, False), "MenuItem": control("menuitem", 2, indicator="menuitem", text_normal_color=ink,
                                                                                **{**chosen, "text_focus_color": pick}, **wide),
        "MenuBarItem": control("menubaritem", 2, text_normal_color=ink, **{**chosen, "text_focus_color": pick}, **wide),
        "TitleBar": control("titlebar", 0, indicator="mdi", indicator_size=12, text_normal_color=mix(p["title_text"], p["title"], 0.6),
                            text_focus_color=p["title_text"], text_bold="true"),
        "Menu": control("menu"), "GroupBox": control("group", text_margin=0, text_normal_color=ink, text_focus_color=ink),
        "ToolTip": control("tooltip", 3, text_margin=2), "StatusBar": control("common", 0, False), "Window": {"interior": "false"}}
    return "\n".join(f"[{name}]\n" + "".join(f"{key}={value}\n" for key, value in rows.items())
                     for name, rows in sections.items())


def write_kvantum(parts, folder) -> None: #vers 1
    """Kvantum theme folder: <name>.kvconfig and <name>.svg."""
    folder = Path(folder)
    folder.mkdir(parents=True)
    (folder / f"{folder.name}.kvconfig").write_text(_config(parts), encoding="utf-8")
    (folder / f"{folder.name}.svg").write_text(_drawing(parts), encoding="utf-8")
