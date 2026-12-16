#this belongs in apps/utils/depends/appsys_theme_write.py - Version: 2
# X-Seti - December16 2026 - IMG Factory 1.6 - App Settings write desktop themes

"""
Write an App Settings theme as a desktop theme: KDE colour scheme, Plasma style, qt5ct / qt6ct, GTK 3 / 4,
Oomox, Metacity / Marco and xfwm4. Kvantum is in appsys_kvantum_write.py.

Emerald draws its borders from picture files, so a theme can't be made from colours alone.
"""

##Methods list -
# safe_name
# write_gtk
# write_kde
# write_metacity
# write_oomox
# write_plasma
# write_qtct
# write_theme
# write_xfwm4
# _index_theme
# _rgb
# _xpm

import json
import re
from pathlib import Path

from PyQt6.QtGui import QColor

from apps.utils.depends.appsys_kvantum_write import write_kvantum
from apps.utils.depends.appsys_theme_read import QT_ROLES, is_dark, mix, parts_from_theme

# Format: (label, where it goes under the home folder, how to switch it on)
TARGETS = {
    "kde": ("KDE colour scheme", ".local/share/color-schemes", "System Settings > Colours"),
    "plasma": ("Plasma style", ".local/share/plasma/desktoptheme", "System Settings > Plasma Style"),
    "kvantum": ("Kvantum theme", ".config/Kvantum", "Kvantum Manager > Change/Delete Theme"),
    "qtct": ("Qt colour scheme (qt5ct / qt6ct)", ".config/qt6ct/colors", "qt6ct > Appearance > Colour scheme"),
    "gtk": ("GTK 3 / 4 theme (GNOME, MATE, Xfce)", ".themes", "the desktop's appearance settings"),
    "oomox": ("Oomox / Themix colours", ".config/oomox/colors", "Themix > User"),
    "metacity": ("Window border: Metacity / Marco", ".themes", "MATE or GNOME window border settings"),
    "xfwm4": ("Window border: xfwm4", ".themes", "Xfce Window Manager settings")}


def safe_name(name) -> str: #vers 1
    """Name usable as a file or folder in every engine."""
    return re.sub(r"[^\w.-]+", "-", name, flags=re.A).strip("-.") or "Theme"


def _rgb(color) -> str: #vers 1
    return ",".join(str(v) for v in QColor(color).getRgb()[:3])


def write_kde(parts, path) -> None: #vers 1
    """KDE colour scheme file."""
    p = parts
    same = {"DecorationFocus": p["accent"], "DecorationHover": p["hover"], "ForegroundActive": p["link"],
            "ForegroundLink": p["link"], "ForegroundVisited": mix(p["link"], p["bad"], 0.6),
            "ForegroundNegative": p["bad"], "ForegroundNeutral": p["warn"], "ForegroundPositive": p["good"]}

    def group(name, back, other, ink, dim): #vers 1
        values = {**same, "BackgroundNormal": back, "BackgroundAlternate": other, "ForegroundNormal": ink,
                  "ForegroundInactive": dim}
        return [f"[Colors:{name}]"] + [f"{k}={_rgb(v)}" for k, v in sorted(values.items())] + [""]
    out = ["[ColorEffects:Disabled]", f"Color={_rgb(p['window'])}", "ColorAmount=0", "ColorEffect=0",
           "ContrastAmount=0.5", "ContrastEffect=1", "IntensityAmount=0", "IntensityEffect=0", "",
           "[ColorEffects:Inactive]", "ChangeSelectionColor=false", f"Color={_rgb(p['window'])}", "ColorAmount=0",
           "ColorEffect=0", "ContrastAmount=0", "ContrastEffect=0", "Enable=false", "IntensityAmount=0",
           "IntensityEffect=0", ""]
    out += group("Window", p["window"], p["window_alt"], p["window_text"], p["dim_text"])
    out += group("View", p["base"], p["base_alt"], p["text"], p["dim_text"])
    out += group("Button", p["button"], p["button_pressed"], p["button_text"], mix(p["button_text"], p["button"], 0.7))
    out += group("Selection", p["highlight"], p["highlight"], p["highlight_text"], mix(p["highlight_text"], p["highlight"], 0.7))
    out += group("Tooltip", p["tooltip"], p["tooltip"], p["tooltip_text"], mix(p["tooltip_text"], p["tooltip"], 0.7))
    out += group("Header", p["toolbar"], p["window"], p["window_text"], p["dim_text"])
    out += group("Complementary", p["title"], p["window"], p["title_text"], mix(p["title_text"], p["title"], 0.7))
    dim = mix(p["title_text"], p["title"], 0.6)
    out += ["[General]", f"ColorScheme={safe_name(p['name'])}", f"Name={p['name']}", "shadeSortColumn=true", "",
            "[KDE]", "contrast=4", "", "[WM]", f"activeBackground={_rgb(p['title'])}", f"activeBlend={_rgb(p['title'])}",
            f"activeForeground={_rgb(p['title_text'])}", f"inactiveBackground={_rgb(mix(p['title'], p['window'], 0.5))}",
            f"inactiveBlend={_rgb(mix(p['title'], p['window'], 0.5))}", f"inactiveForeground={_rgb(dim)}", ""]
    Path(path).write_text("\n".join(out), encoding="utf-8")


def write_plasma(parts, folder) -> None: #vers 1
    """Plasma style folder: colours only, shapes come from the default style."""
    folder = Path(folder)
    folder.mkdir(parents=True)
    write_kde(parts, folder / "colors")
    (folder / "metadata.json").write_text(json.dumps({
        "KPlugin": {"Id": folder.name, "Name": parts["name"], "Category": "", "EnabledByDefault": True,
                    "Description": "Exported from App Settings", "Version": "1.0"},
        "X-Plasma-API": "5.0"}, indent=4), encoding="utf-8")


def write_qtct(parts, path) -> None: #vers 1
    """qt5ct / qt6ct colour scheme."""
    p = parts
    roles = {**p, "light": mix("#ffffff", p["button"], 0.35), "midlight": mix("#ffffff", p["button"], 0.18),
             "dark": mix("#000000", p["button"], 0.4), "mid": mix("#000000", p["button"], 0.2), "bright": "#ffffff",
             "shadow": mix("#000000", p["window"], 0.7), "visited": mix(p["link"], p["bad"], 0.6)}

    def row(**changed): #vers 1
        use = {**roles, **changed}
        return ", ".join("#ff" + use.get(role, p["window"])[1:] for role in QT_ROLES[:21])
    off = p["disabled"]
    Path(path).write_text("[ColorScheme]\n"
                          f"active_colors={row()}\n"
                          f"disabled_colors={row(window_text=off, text=off, button_text=off, highlight_text=off)}\n"
                          f"inactive_colors={row()}\n", encoding="utf-8")


def write_oomox(parts, path) -> None: #vers 1
    """Oomox / Themix colour file."""
    p = {k: v.lstrip("#") for k, v in parts.items()}
    values = {"NAME": safe_name(parts["name"]), "BG": p["window"], "FG": p["window_text"], "TXT_BG": p["base"],
              "TXT_FG": p["text"], "SEL_BG": p["highlight"], "SEL_FG": p["highlight_text"], "ACCENT_BG": p["accent"],
              "BTN_BG": p["button"], "BTN_FG": p["button_text"], "HDR_BG": p["title"], "HDR_FG": p["title_text"],
              "MENU_BG": p["title"], "MENU_FG": p["title_text"], "HDR_BTN_BG": p["button"], "HDR_BTN_FG": p["button_text"],
              "WM_BORDER_FOCUS": p["accent"], "WM_BORDER_UNFOCUS": p["border"], "ICONS_DARK": p["border"],
              "ICONS_MEDIUM": p["accent"], "ICONS_LIGHT": p["highlight"], "ICONS_LIGHT_FOLDER": p["highlight"],
              "GRADIENT": "0.0", "ROUNDNESS": "4", "SPACING": "3", "GTK3_GENERATE_DARK": "False"}
    Path(path).write_text("".join(f"{k}={v}\n" for k, v in values.items()), encoding="utf-8")


def _index_theme(parts, folder, key, wanted) -> None: #vers 1
    """index.theme naming this part; lines for other parts in the folder stay."""
    path = Path(folder) / "index.theme"
    lines = path.read_text(encoding="utf-8").splitlines() if path.exists() else [
        "[Desktop Entry]", "Type=X-GNOME-Metatheme", f"Name={parts['name']}", "Comment=Exported from App Settings",
        "Encoding=UTF-8", "", "[X-GNOME-Metatheme]"]
    if not any(line.startswith(key + "=") for line in lines):
        lines.append(f"{key}={wanted}")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def write_gtk(parts, folder) -> None: #vers 1
    """GTK 3 and GTK 4 theme: the toolkit's own shapes in these colours."""
    folder, p = Path(folder), parts
    names = {
        "theme_bg_color": "window", "theme_fg_color": "window_text", "theme_base_color": "base", "theme_text_color": "text",
        "theme_selected_bg_color": "highlight", "theme_selected_fg_color": "highlight_text",
        "insensitive_fg_color": "disabled", "insensitive_bg_color": "window", "insensitive_base_color": "base",
        "theme_unfocused_bg_color": "window", "theme_unfocused_fg_color": "window_text",
        "theme_unfocused_base_color": "base", "theme_unfocused_text_color": "text",
        "theme_unfocused_selected_bg_color": "highlight", "theme_unfocused_selected_fg_color": "highlight_text",
        "borders": "border", "unfocused_borders": "border", "link_color": "link", "warning_color": "warn",
        "error_color": "bad", "success_color": "good", "theme_button_bg": "button", "theme_button_fg": "button_text",
        "tooltip_bg_color": "tooltip", "tooltip_fg_color": "tooltip_text", "wm_bg": "title", "wm_title": "title_text",
        # libadwaita
        "window_bg_color": "window", "window_fg_color": "window_text", "view_bg_color": "base", "view_fg_color": "text",
        "accent_bg_color": "highlight", "accent_fg_color": "highlight_text", "accent_color": "link",
        "headerbar_bg_color": "title", "headerbar_fg_color": "title_text", "popover_bg_color": "menu",
        "popover_fg_color": "button_text", "card_bg_color": "base", "card_fg_color": "text", "dialog_bg_color": "window",
        "dialog_fg_color": "window_text", "sidebar_bg_color": "window", "sidebar_fg_color": "window_text"}
    css = "".join(f"@define-color {name} {p[part]};\n" for name, part in names.items())
    css += f"""
window, dialog, .background {{ background-color: {p['window']}; color: {p['window_text']}; }}
headerbar, .titlebar {{ background: {p['title']}; color: {p['title_text']}; border-color: {p['border']}; }}
entry, spinbutton, textview text, .view, treeview.view, list, listview, columnview {{
  background-color: {p['base']}; color: {p['text']}; border-color: {p['border']}; }}
button {{ background: {p['button']}; color: {p['button_text']}; border-color: {p['border']}; text-shadow: none;
  box-shadow: none; }}
button:hover {{ background: {p['button_hover']}; }}
button:active, button:checked {{ background: {p['button_pressed']}; }}
button:disabled, button:disabled label, entry:disabled, label:disabled {{ color: {p['disabled']}; }}
button:disabled {{ background: {p['button']}; border-color: {p['border']}; }}
menu, popover, popover contents, .menu {{ background-color: {p['menu']}; color: {p['button_text']}; }}
menubar, toolbar, notebook header {{ background-color: {p['toolbar']}; color: {p['window_text']};
  border-color: {p['border']}; }}
treeview.view header button {{ background: {p['window']}; color: {p['window_text']}; }}
selection, .view:selected, treeview.view:selected, row:selected, menuitem:hover, entry selection,
textview text selection {{ background-color: {p['highlight']}; color: {p['highlight_text']}; }}
check:checked, radio:checked, switch:checked, scale highlight, progressbar progress, progressbar > trough > progress {{
  background: {p['accent']}; border-color: {p['accent']}; }}
scale slider, switch slider {{ background: {p['button']}; border-color: {p['border']}; }}
scale trough, progressbar trough {{ background: {p['border']}; }}
scrollbar {{ background-color: {p['base']}; }}
scrollbar slider {{ background-color: {p['border']}; }}
scrollbar slider:hover {{ background-color: {p['accent']}; }}
tooltip, tooltip.background {{ background-color: {p['tooltip']}; color: {p['tooltip_text']}; }}
separator, paned > separator {{ background: {p['border']}; }}
"""
    dark = is_dark(p["window"])
    for sub, base in (("gtk-3.0", f"Adwaita/gtk-contained{'-dark' if dark else ''}.css"),
                      ("gtk-4.0", f"Default/Default-{'dark' if dark else 'light'}.css")):
        (folder / sub).mkdir(parents=True)
        (folder / sub / "gtk.css").write_text(
            f'@import url("resource:///org/gtk/libgtk/theme/{base}");\n{css}', encoding="utf-8")
    _index_theme(parts, folder, "GtkTheme", folder.name)


def write_metacity(parts, folder) -> None: #vers 1
    """Metacity / Marco border theme, drawn with plain shapes."""
    p = parts
    off, off_ink = mix(p["title"], p["window"], 0.5), mix(p["title_text"], p["title"], 0.6)
    icons = {"close": '<line color="{c}" x1="5" y1="5" x2="width-6" y2="height-6" width="2"/>'
                      '<line color="{c}" x1="width-6" y1="5" x2="5" y2="height-6" width="2"/>',
             "maximize": '<rectangle color="{c}" x="5" y="5" width="width-11" height="height-11"/>',
             "minimize": '<line color="{c}" x1="5" y1="height-7" x2="width-5" y2="height-7" width="2"/>',
             "menu": '<line color="{c}" x1="5" y1="height/2-3" x2="width-5" y2="height/2-3"/>'
                     '<line color="{c}" x1="5" y1="height/2" x2="width-5" y2="height/2"/>'
                     '<line color="{c}" x1="5" y1="height/2+3" x2="width-5" y2="height/2+3"/>'}
    ops = []
    for state, bar, ink in (("on", p["title"], p["title_text"]), ("off", off, off_ink)):
        ops.append(f'<draw_ops name="bar_{state}"><rectangle color="{bar}" x="0" y="0" width="width" height="height" '
                   'filled="true"/></draw_ops>')
        ops.append(f'<draw_ops name="title_{state}"><title color="{ink}" x="(0 `max` ((width-title_width)/2))" '
                   'y="(0 `max` ((height-title_height)/2))"/></draw_ops>')
        for name, shape in icons.items():
            ops.append(f'<draw_ops name="{name}_{state}">{shape.format(c=ink)}</draw_ops>')
    for look, back in (("hover", p["button_hover"]), ("press", p["button_pressed"])):
        for name, shape in icons.items():
            fill = p["bad"] if name == "close" else back
            ops.append(f'<draw_ops name="{name}_{look}"><rectangle color="{fill}" x="1" y="1" width="width-2" '
                       f'height="height-2" filled="true"/>{shape.format(c="#ffffff" if is_dark(fill) else "#000000")}</draw_ops>')
    ops.append('<draw_ops name="nothing"><rectangle color="#000000" x="0" y="0" width="0" height="0"/></draw_ops>')

    def style(state): #vers 1
        rows = [f'<piece position="entire_background" draw_ops="bar_{state}"/>',
                f'<piece position="title" draw_ops="title_{state}"/>']
        for name in icons:
            for look, ops_name in (("normal", state), ("prelight", "hover"), ("pressed", "press")):
                rows.append(f'<button function="{name}" state="{look}" draw_ops="{name}_{ops_name}"/>')
        for name in ("shade", "unshade", "above", "unabove", "stick", "unstick"):
            rows += [f'<button function="{name}" state="{look}" draw_ops="nothing"/>'
                     for look in ("normal", "prelight", "pressed")]
        return "\n    ".join(rows)

    def geometry(name, side, bottom): #vers 1
        sizes = {"left_width": side, "right_width": side, "bottom_height": bottom, "left_titlebar_edge": 4,
                 "right_titlebar_edge": 4, "title_vertical_pad": 4, "button_width": 22, "button_height": 22}
        return (f'<frame_geometry name="{name}" rounded_top_left="false" rounded_top_right="false">\n  '
                + "\n  ".join(f'<distance name="{k}" value="{v}"/>' for k, v in sizes.items())
                + '\n  <border name="title_border" left="4" right="4" top="3" bottom="3"/>'
                  '\n  <border name="button_border" left="1" right="1" top="3" bottom="3"/>\n</frame_geometry>')
    frames = []
    for state in ("normal", "maximized", "shaded", "maximized_and_shaded"):
        for focus, look in (("yes", "on"), ("no", "off")):
            kind = "full" if "maximized" in state else "normal"
            for resize in (("both", "none", "vertical", "horizontal") if state == "normal" else (None,)):
                at = f' resize="{resize}"' if resize else ""
                frames.append(f'<frame focus="{focus}" state="{state}"{at} style="{kind}_{look}"/>')
    styles = "\n".join(f'<frame_style name="{kind}_{look}" geometry="{kind}">\n    {style(look)}\n</frame_style>'
                       for kind in ("normal", "full") for look in ("on", "off"))
    windows = "\n".join(f'<window type="{kind}" style_set="normal"/>'
                        for kind in ("normal", "dialog", "modal_dialog", "menu", "utility", "border"))
    name = re.sub(r"[<>&]", "", p["name"])
    folder = Path(folder)
    (folder / "metacity-1").mkdir(parents=True)
    (folder / "metacity-1" / "metacity-theme-2.xml").write_text(
        f'<?xml version="1.0"?>\n<metacity_theme>\n<info>\n  <name>{name}</name>\n  <author>App Settings</author>\n'
        f'  <copyright>App Settings</copyright>\n  <date>2026</date>\n  <description>Exported from App Settings</description>\n'
        f'</info>\n{geometry("normal", 3, 4)}\n{geometry("full", 0, 0)}\n' + "\n".join(ops)
        + f'\n{styles}\n<frame_style_set name="normal">\n  ' + "\n  ".join(frames)
        + f'\n</frame_style_set>\n{windows}\n</metacity_theme>\n', encoding="utf-8")
    _index_theme(parts, folder, "MetacityTheme", folder.name)


def _xpm(name, width, height, back, ink="", dots=()) -> str: #vers 1
    """XPM picture: plain back with dots in ink."""
    dots = set(dots)
    rows = ['"' + "".join("#" if (x, y) in dots else "." for x in range(width)) + '"' for y in range(height)]
    return (f"/* XPM */\nstatic char * {name}_xpm[] = {{\n\"{width} {height} 2 1\",\n\". c {back}\",\n\"# c {ink or back}\",\n"
            + ",\n".join(rows) + "};\n")


def write_xfwm4(parts, folder) -> None: #vers 1
    """xfwm4 border theme: plain title bar and drawn buttons."""
    p, size = parts, 24
    folder = Path(folder) / "xfwm4"
    folder.mkdir(parents=True)
    off, off_ink = mix(p["title"], p["window"], 0.5), mix(p["title_text"], p["title"], 0.6)
    a, b = 7, 16                                         # icon area inside the button
    line = range(a, b + 1)
    box = [(x, y) for x in line for y in (a, a + 1, b)] + [(x, y) for x in (a, b) for y in line]
    icons = {"close": [(x + d, x) for x in line for d in (0, 1)] + [(a + b - x + d, x) for x in line for d in (0, 1)],
             "maximize": box, "maximize-toggled": [(x, y) for x, y in box if y > a + 1] + [(x, a + 2) for x in line],
             "hide": [(x, y) for x in line for y in (b - 1, b)],
             "menu": [(x, y) for x in line for y in (a + 1, a + 5, a + 9)],
             "shade": [(x, y) for x in line for y in (a, a + 1)], "shade-toggled": [(x, y) for x in line for y in (a, b)],
             "stick": [(x, y) for x in range(10, 14) for y in range(10, 14)],
             "stick-toggled": [(x, y) for x in range(9, 15) for y in range(9, 15)]}

    def save(name, *picture): #vers 1
        (folder / f"{name}.xpm").write_text(_xpm(re.sub(r"\W", "_", name), *picture), encoding="ascii")
    for state, back, ink in (("active", p["title"], p["title_text"]), ("inactive", off, off_ink)):
        for number in range(1, 6):
            save(f"title-{number}-{state}", 2, size, back)
        for name, width, height in (("top-left", 4, size), ("top-right", 4, size), ("left", 3, 2), ("right", 3, 2),
                                    ("bottom", 2, 4), ("bottom-left", 4, 4), ("bottom-right", 4, 4)):
            save(f"{name}-{state}", width, height, back)
        for name, dots in icons.items():
            save(f"{name}-{state}", size, size, back, ink, dots)
    for look, back in (("prelight", p["button_hover"]), ("pressed", p["button_pressed"])):
        for name, dots in icons.items():
            fill = p["bad"] if name == "close" else back
            save(f"{name}-{look}", size, size, fill, "#ffffff" if is_dark(fill) else "#000000", dots)
    (folder / "themerc").write_text(
        f"active_text_color={p['title_text']}\ninactive_text_color={off_ink}\nbutton_offset=2\nbutton_spacing=0\n"
        "button_layout=O|HMC\nfull_width_title=true\ntitle_alignment=center\ntitle_shadow_active=false\n"
        "title_shadow_inactive=false\ntitle_vertical_offset_active=0\ntitle_vertical_offset_inactive=0\nmaximized_offset=0\n"
        "show_app_icon=false\n", encoding="utf-8")


def write_theme(target, theme, folder) -> Path: #vers 2
    """Write theme as target into folder; FileExistsError when it is already there."""
    parts = parts_from_theme(theme)
    folder, name = Path(folder), safe_name(parts["name"])
    folder.mkdir(parents=True, exist_ok=True)
    path = folder / (name + {"kde": ".colors", "qtct": ".conf"}.get(target, ""))
    if target == "kvantum" and name in ("Default", "Kvantum"):
        path = folder / f"{name}-App"                    # names Kvantum keeps for itself
    inside = {"gtk": "gtk-3.0", "metacity": "metacity-1", "xfwm4": "xfwm4"}.get(target)   # these share one folder
    if (path / inside if inside else path).exists():
        raise FileExistsError(str(path))
    {"kde": write_kde, "plasma": write_plasma, "kvantum": write_kvantum, "qtct": write_qtct, "gtk": write_gtk, "oomox": write_oomox,
     "metacity": write_metacity, "xfwm4": write_xfwm4}[target](parts, path)
    return path
