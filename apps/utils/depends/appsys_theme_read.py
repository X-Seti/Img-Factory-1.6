#this belongs in apps/utils/depends/appsys_theme_read.py - Version: 1
# X-Seti - December16 2026 - IMG Factory 1.6 - App Settings read desktop themes

"""
Read desktop themes into App Settings themes: KDE / Plasma, Kvantum, Qt (qt5ct / qt6ct), GTK 2 / 3 / 4,
Oomox, Metacity / Marco, xfwm4 and Emerald.

Each reader returns "parts": window, window_text, base, text, button, highlight, title ... as '#rrggbb'.
theme_from_parts() turns parts into a theme; a window border theme only holds title bar colours,
so those are laid over the theme in use.
"""

##Methods list -
# average_color
# border_only
# css_color
# find_themes
# guess_engine
# is_dark
# mix
# parts_from_theme
# read_css
# read_emerald
# read_gtk
# read_gtkrc
# read_kde
# read_kvantum
# read_metacity
# read_oomox
# read_qtct
# read_theme
# read_xfwm4
# resource_texts
# shade
# theme_from_parts
# _border_fill
# _first
# _ini
# _kde_color
# _split_args

import copy
import os
import re
import struct
import tarfile
import xml.etree.ElementTree as ET
import zlib
from pathlib import Path

from PyQt6.QtGui import QColor, QImage

ENGINES = ("KDE / Plasma", "Kvantum", "Qt (qt5ct / qt6ct)", "GTK", "Oomox", "Metacity / Marco", "xfwm4", "Emerald")
BORDER_ENGINES = ("Metacity / Marco", "xfwm4", "Emerald")
# qt5ct / qt6ct list the colours in QPalette order
QT_ROLES = ("window_text", "button", "light", "midlight", "dark", "mid", "text", "bright", "button_text", "base",
            "window", "shadow", "highlight", "highlight_text", "link", "visited", "base_alt", "", "tooltip",
            "tooltip_text", "placeholder", "accent")


# - Colours

def mix(a, b, part) -> str: #vers 1
    """part (0-1) of a over b."""
    qa, qb = QColor(a), QColor(b)
    return "#%02x%02x%02x" % tuple(round(x * part + y * (1 - part)) for x, y in zip(qa.getRgb()[:3], qb.getRgb()[:3]))


def shade(color, factor) -> str: #vers 1
    """GTK shade(): lightness and saturation times factor."""
    h, s, l, _a = QColor(color).getHslF()
    return QColor.fromHslF(max(0.0, h), min(1.0, s * factor), min(1.0, l * factor)).name()


def is_dark(color) -> bool: #vers 1
    return QColor(color).lightness() < 128


def average_color(path) -> str: #vers 1
    """Mean colour of an image's solid pixels, '' if it has none."""
    image = QImage(str(path))
    if image.isNull():
        return ""
    image = image.convertToFormat(QImage.Format.Format_ARGB32)
    total, count = [0, 0, 0], 0
    for y in range(0, image.height(), max(1, image.height() // 24)):
        for x in range(0, image.width(), max(1, image.width() // 24)):
            c = image.pixelColor(x, y)
            if c.alpha() > 200:
                total = [t + v for t, v in zip(total, c.getRgb()[:3])]
                count += 1
    return "#%02x%02x%02x" % tuple(t // count for t in total) if count else ""


def _split_args(text) -> list: #vers 1
    """Arguments of a colour function; brackets inside stay together."""
    out, depth, part = [], 0, ""
    for ch in text:
        depth += (ch == "(") - (ch == ")")
        if ch == "," and not depth:
            out.append(part.strip())
            part = ""
        else:
            part += ch
    return out + [part.strip()] if part.strip() else out


def css_color(value, names, behind="#ffffff", depth=0) -> str: #vers 1
    """'#rrggbb' from a GTK / CSS colour; see-through colours are laid over behind. '' if unknown."""
    value = (value or "").strip().rstrip(";").strip()
    if not value or depth > 20:
        return ""
    if value.startswith("@"):
        return css_color(names.get(value[1:], ""), names, behind, depth + 1)
    if value.startswith("#"):
        digits = value[1:]
        if len(digits) in (3, 4):
            digits = "".join(ch * 2 for ch in digits)
        if len(digits) == 12:                            # GTK 2: 16 bits a channel
            digits = digits[0:2] + digits[4:6] + digits[8:10]
        if not re.fullmatch(r"[0-9a-fA-F]{6}([0-9a-fA-F]{2})?", digits):
            return ""
        solid = "#" + digits[:6].lower()
        return mix(solid, behind, int(digits[6:], 16) / 255) if len(digits) == 8 else solid
    call = re.fullmatch(r"([\w-]+)\s*\((.*)\)", value, re.S)
    if not call:
        return QColor(value).name() if re.fullmatch(r"[A-Za-z]+", value) and value != "transparent" \
            and QColor.isValidColorName(value) else ""
    name, args = call[1], _split_args(call[2])
    if name in ("rgb", "rgba"):
        numbers = re.findall(r"[\d.]+%?", call[2])
        if len(numbers) < 3:
            return css_color(args[0], names, behind, depth + 1) if args else ""
        rgb = [round(float(n[:-1]) * 2.55) if n.endswith("%") else round(float(n)) for n in numbers[:3]]
        solid = "#%02x%02x%02x" % tuple(min(255, n) for n in rgb)
        return mix(solid, behind, min(1.0, float(numbers[3].rstrip("%")))) if len(numbers) > 3 else solid
    first = css_color(args[0], names, behind, depth + 1) if args else ""
    if not first:
        return ""
    if name in ("shade", "alpha", "mix") and len(args) > 1:
        number = float(args[-1]) if re.fullmatch(r"-?[\d.]+", args[-1]) else 1.0
        if name == "shade":
            return shade(first, number)
        if name == "alpha":
            return mix(first, behind, min(1.0, number))
        second = css_color(args[1], names, behind, depth + 1)
        return mix(second, first, number) if second else first
    return {"lighter": shade(first, 1.3), "darker": shade(first, 0.7)}.get(name, "")


def _first(colors, *keys) -> str: #vers 1
    return next((colors[k] for k in keys if colors.get(k)), "")


def _ini(text) -> dict: #vers 1
    """{section: {key: value}}; keys before any section are under ''."""
    out, keys = {}, {}
    out[""] = keys
    for line in text.lstrip("\ufeff").splitlines():
        line = line.strip()
        if line.startswith("[") and line.endswith("]"):
            keys = out.setdefault(line[1:-1], {})
        elif "=" in line and line[0] not in "#;":
            key, value = line.split("=", 1)
            keys[key.strip()] = value.strip().strip('"')
    return out


# - KDE, Kvantum, Qt, Oomox

def _kde_color(value) -> str: #vers 1
    """KDE 'r,g,b' (or '#rrggbb')."""
    numbers = re.findall(r"\d+", value or "")
    if (value or "").startswith("#"):
        return css_color(value, {})
    return "#%02x%02x%02x" % tuple(min(255, int(n)) for n in numbers[:3]) if len(numbers) >= 3 else ""


def read_kde(path) -> dict: #vers 1
    """KDE colour scheme (.colors) or a Plasma style's colors file."""
    ini = _ini(Path(path).read_text(encoding="utf-8", errors="replace"))

    def get(section, key): #vers 1
        return _kde_color(ini.get(section, {}).get(key))
    window, view, button = "Colors:Window", "Colors:View", "Colors:Button"
    parts = {
        "window": get(window, "BackgroundNormal"), "window_alt": get(window, "BackgroundAlternate"),
        "window_text": get(window, "ForegroundNormal"), "dim_text": get(window, "ForegroundInactive"),
        "base": get(view, "BackgroundNormal"), "base_alt": get(view, "BackgroundAlternate"),
        "text": get(view, "ForegroundNormal"), "link": get(view, "ForegroundLink"),
        "button": get(button, "BackgroundNormal"), "button_text": get(button, "ForegroundNormal"),
        "button_pressed": get(button, "BackgroundAlternate"), "accent": get(button, "DecorationFocus"),
        "hover": get(button, "DecorationHover"),
        "highlight": get("Colors:Selection", "BackgroundNormal"),
        "highlight_text": get("Colors:Selection", "ForegroundNormal"),
        "tooltip": get("Colors:Tooltip", "BackgroundNormal"), "tooltip_text": get("Colors:Tooltip", "ForegroundNormal"),
        "toolbar": get("Colors:Header", "BackgroundNormal"),
        "title": get("WM", "activeBackground"), "title_text": get("WM", "activeForeground"),
        "good": get(view, "ForegroundPositive"), "warn": get(view, "ForegroundNeutral"),
        "bad": get(view, "ForegroundNegative")}
    general = ini.get("General", {})
    return {"name": general.get("Name") or general.get("ColorScheme") or Path(path).stem, **parts}


def read_kvantum(path) -> dict: #vers 1
    """Kvantum theme (.kvconfig): its GeneralColors."""
    ini = _ini(Path(path).read_text(encoding="utf-8", errors="replace"))
    colors = {k: css_color(v, {}) for k, v in ini.get("GeneralColors", {}).items()}
    names = {"window": "window.color", "window_alt": "inactive.window.color", "base": "base.color",
             "base_alt": "alt.base.color", "button": "button.color", "light": "light.color",
             "midlight": "mid.light.color", "dark": "dark.color", "mid": "mid.color", "highlight": "highlight.color",
             "text": "text.color", "window_text": "window.text.color", "button_text": "button.text.color",
             "disabled": "disabled.text.color", "highlight_text": "highlight.text.color", "link": "link.color",
             "tooltip": "tooltip.base.color", "tooltip_text": "tooltip.text.color",
             "placeholder": "placeholder.text.color"}
    return {"name": Path(path).stem, **{part: colors.get(key, "") for part, key in names.items()}}


def read_qtct(path) -> dict: #vers 1
    """qt5ct / qt6ct colour scheme (.conf)."""
    scheme = _ini(Path(path).read_text(encoding="utf-8", errors="replace")).get("ColorScheme", {})

    def row(key): #vers 1
        found = [c.strip() for c in (scheme.get(key) or "").split(",")]
        return {role: QColor(c).name() for role, c in zip(QT_ROLES, found) if role and QColor.isValidColorName(c)}
    parts = row("active_colors")
    if "placeholder" in parts:                           # half see-through text
        c = QColor((scheme["active_colors"].split(",")[QT_ROLES.index("placeholder")]).strip())
        parts["placeholder"] = mix(c.name(), parts.get("base", "#ffffff"), c.alphaF())
    parts["disabled"] = row("disabled_colors").get("window_text", "")
    return {"name": Path(path).stem, **parts}


def read_oomox(path) -> dict: #vers 1
    """Oomox / Themix colour file (KEY=value)."""
    values = dict(line.split("=", 1) for line in Path(path).read_text(encoding="utf-8", errors="replace").splitlines()
                  if "=" in line and not line.startswith("#"))
    c = {k.strip(): css_color("#" + v.strip().lstrip("#"), {}) for k, v in values.items()
         if re.fullmatch(r"#?[0-9a-fA-F]{6}", v.strip())}
    name = values.get("NAME", "").strip().strip('"').split("/")[-1] or Path(path).name
    return {"name": name, "window": c.get("BG", ""), "window_text": c.get("FG", ""), "base": c.get("TXT_BG", ""),
            "text": c.get("TXT_FG", ""), "button": c.get("BTN_BG", ""), "button_text": c.get("BTN_FG", ""),
            "highlight": c.get("SEL_BG", ""), "highlight_text": c.get("SEL_FG", ""), "accent": c.get("ACCENT_BG", ""),
            "title": _first(c, "HDR_BG", "MENU_BG"), "title_text": _first(c, "HDR_FG", "MENU_FG"),
            "menu": c.get("MENU_BG", ""), "menu_text": c.get("MENU_FG", "")}


# - GTK

def resource_texts(path) -> dict: #vers 1
    """{inner path: bytes} of the css files in a .gresource file (GVDB)."""
    data = Path(path).read_bytes()
    if data[:8] != b"GVariant":
        return {}
    start, end = struct.unpack_from("<II", data, 16)
    bloom, buckets = struct.unpack_from("<II", data, start)
    first = start + 8 + (bloom & 0x7FFFFFF) * 4 + buckets * 4
    items = [struct.unpack_from("<IIIHBxII", data, at) for at in range(first, end - 23, 24)]

    def full_name(index): #vers 1
        text = ""
        for _step in range(len(items)):
            _hash, parent, key, size, _type, _a, _b = items[index]
            text = data[key:key + size].decode("utf-8", "replace") + text
            if parent >= len(items):
                break
            index = parent
        return text
    out = {}
    for index, (_hash, _parent, _key, _size, kind, at, to) in enumerate(items):
        if kind != ord("v") or at % 8 or to > len(data):
            continue
        name = full_name(index)
        if name.endswith(".css"):
            _length, flags = struct.unpack_from("<II", data, at)
            body = data[at + 8:to]
            out[name] = zlib.decompressobj().decompress(body) if flags & 1 else body
    return out


def read_css(path, depth=0) -> tuple: #vers 1
    """(colour names, css text) of a GTK css file, following @import and compiled resources."""
    path = Path(path)
    if depth > 5 or not path.is_file():
        return {}, ""
    text = re.sub(r"/\*.*?\*/", "", path.read_text(encoding="utf-8", errors="replace"), flags=re.S)
    names, body = {}, ""
    for target in re.findall(r"@import\s+(?:url\()?\s*[\"']([^\"']+)[\"']", text):
        if target.startswith("resource://"):
            for store in sorted(path.parent.glob("*.gresource")):
                found = resource_texts(store)
                inner = found.get(target[len("resource://"):], b"").decode("utf-8", "replace")
                more = re.findall(r"@import\s+(?:url\()?\s*[\"']([^\"']+)[\"']", inner)
                for name in more:                        # one resource importing another
                    key = name[len("resource://"):] if name.startswith("resource://") else \
                        os.path.normpath(os.path.join(os.path.dirname(target[len("resource://"):]), name))
                    body += found.get(key, b"").decode("utf-8", "replace")
                body += inner
        else:
            more_names, more_body = read_css(path.parent / target, depth + 1)
            names.update(more_names)
            body += more_body
    body += text
    names.update(re.findall(r"@define-color\s+([\w-]+)\s+([^;]+);", body))
    return names, body


def read_gtkrc(path) -> dict: #vers 1
    """Colour names from a GTK 2 gtkrc (gtk-color-scheme)."""
    names = {}
    for line in Path(path).read_text(encoding="utf-8", errors="replace").splitlines():
        line = line.strip()
        if re.match(r"gtk[-_]color[-_]scheme", line):
            names.update(re.findall(r"([\w-]+)\s*:\s*(#[0-9a-fA-F]+|[A-Za-z]+)", line.replace("\\n", ";")))
    return names


def read_gtk(folder) -> dict: #vers 1
    """GTK theme folder: GTK 3 or 4 css, else the GTK 2 gtkrc."""
    folder = Path(folder)
    names, text = {}, ""
    for sub in ("gtk-3.0", "gtk-4.0", "gtk-3.20"):
        names, text = read_css(folder / sub / "gtk.css")
        if _first(names, "theme_bg_color", "window_bg_color", "bg_color"):
            break
    else:
        rc = folder / "gtk-2.0" / "gtkrc"
        names = read_gtkrc(rc) if rc.is_file() else {}
    window = css_color(_first(names, "theme_bg_color", "window_bg_color", "bg_color"), names)
    base = css_color(_first(names, "theme_base_color", "view_bg_color", "base_color"), names, window or "#ffffff")

    def get(behind, *keys): #vers 1
        return css_color(_first(names, *keys), names, behind or "#ffffff")
    rule = re.search(r"(?:^|[}\s,])button\s*(?:,[^{}]*)?\{([^}]*)\}", text)
    rule = rule[1] if rule else ""
    found = re.search(r"background-color:\s*([^;}]+)", rule) or re.search(r"background-image:[^;}]*?(#[0-9a-fA-F]{3,8})", rule)
    ink = re.search(r"(?:^|[;{\s])color:\s*([^;}]+)", rule)
    return {
        "name": folder.name, "window": window, "window_text": get(window, "theme_fg_color", "window_fg_color", "fg_color"),
        "base": base, "text": get(base, "theme_text_color", "view_fg_color", "text_color"),
        "button": get(window, "theme_button_bg", "button_bg_color", "theme_button_background_normal")
        or css_color(found[1] if found else "", names, window or "#ffffff"),
        "button_text": get(window, "theme_button_fg", "button_fg_color", "theme_button_foreground_normal")
        or css_color(ink[1] if ink else "", names, window or "#ffffff"),
        "highlight": get(window, "theme_selected_bg_color", "accent_bg_color", "selected_bg_color"),
        "highlight_text": get(window, "theme_selected_fg_color", "accent_fg_color", "selected_fg_color"),
        "disabled": get(window, "insensitive_fg_color"), "border": get(window, "borders", "unfocused_borders"),
        "link": get(window, "link_color", "accent_color"), "tooltip": get(window, "tooltip_bg_color", "theme_tooltip_bg_color"),
        "tooltip_text": get(window, "tooltip_fg_color", "theme_tooltip_fg_color"),
        "title": get(window, "wm_bg", "wm_bg_a", "headerbar_bg_color", "titlebar_bg_color", "theme_titlebar_background"),
        "title_text": get(window, "wm_title", "wm_title_focused", "headerbar_fg_color", "titlebar_fg_color"),
        "warn": get(window, "warning_color", "warning_bg_color"), "bad": get(window, "error_color", "error_bg_color"),
        "good": get(window, "success_color", "success_bg_color")}


# - Window borders

def _border_fill(root, ops, folder, value, seen=()) -> str: #vers 1
    """Colour a Metacity drawing fills with: its gradient, else the first solid fill."""
    for op in sorted(ops, key=lambda op: op.tag != "gradient"):      # gradients lie over the plain fill
        color = ""
        if op.tag == "rectangle" and op.get("filled") == "true":
            color = value(op.get("color"))
        elif op.tag == "gradient":
            stops = [c for c in (value(e.get("value")) for e in op.iter("color")) if c]
            color = mix(stops[0], stops[-1], 0.5) if stops else ""
        elif op.tag == "tint" and float(op.get("alpha") or 0) >= 0.8:
            color = value(op.get("color"))
        elif op.tag == "image":
            color = average_color(folder / op.get("filename", ""))
        elif op.tag in ("include", "tile") and op.get("name") not in seen:
            inner = root.find(f"draw_ops[@name='{op.get('name')}']")
            color = _border_fill(root, inner, folder, value, seen + (op.get("name"),)) if inner is not None else ""
        if color:
            return color
    return ""


def read_metacity(path, desktop) -> dict: #vers 1
    """Metacity / Marco / Mutter border theme: title bar and title text of the focused window.
    Themes may borrow the desktop's GTK colours; desktop holds the parts used for those."""
    path = Path(path)
    theme = path.parent.parent
    text = re.sub(r"<!--.*?-->", "", path.read_text(encoding="utf-8", errors="replace"), flags=re.S)
    text = re.sub(r"<!DOCTYPE.*?>", "", text, flags=re.S).replace('="<', '="&lt;')   # version="< 3.1"
    root = ET.fromstring(text.strip())
    constants = {c.get("name"): c.get("value") for c in root.iter("constant")}
    own = read_gtk(theme)
    gtk = own if own["window"] else desktop
    roles = {"bg": "window", "fg": "window_text", "base": "base", "text": "text", "light": "window", "dark": "window",
             "mid": "window"}

    def value(text): #vers 1
        """Colour, constant, or a gtk: / shade/ / blend/ expression."""
        text = constants.get(text, text) or ""
        if text.startswith("shade/"):
            _kind, color, factor = text.split("/")
            return shade(value(color), float(constants.get(factor, factor))) if value(color) else ""
        if text.startswith("blend/"):
            _kind, a, b, part = text.split("/")
            part = float(constants.get(part, part))
            return mix(value(b), value(a), part) if value(a) and value(b) else value(a) or value(b)
        call = re.match(r"gtk:(\w+)\[(\w+)\]", text)
        if call:
            if call[2].upper() == "SELECTED":
                return gtk.get("highlight" if call[1] in ("bg", "base", "dark", "light", "mid") else "highlight_text", "")
            return gtk.get(roles.get(call[1], ""), "")
        call = re.match(r"gtk:custom\(([\w-]+),\s*(.*)\)", text)
        return value(call[2].strip()) if call else css_color(text, {})
    styles = {s.get("name"): s for s in root.iter("frame_style")}
    normal = next((s for s in root.iter("frame_style_set") if s.get("name", "").startswith("normal")),
                  root.find("frame_style_set"))
    frame = next((f for f in normal.iter("frame") if f.get("focus") == "yes" and f.get("state") == "normal"), None) \
        if normal is not None else None
    style = styles.get(frame.get("style")) if frame is not None else None
    title = ink = ""
    while style is not None and not (title and ink):
        pieces = {p.get("position"): p for p in style.iter("piece")}

        def drawing(position): #vers 1
            piece = pieces.get(position)
            if piece is None:
                return None
            return root.find(f"draw_ops[@name='{piece.get('draw_ops')}']") if piece.get("draw_ops") else piece.find("draw_ops")
        for position in ("titlebar", "titlebar_middle", "title", "entire_background"):
            ops = drawing(position)
            title = title or (_border_fill(root, ops, path.parent, value) if ops is not None else "")
        ops = drawing("title")
        words = [value(t.get("color")) for t in ops.iter("title")] if ops is not None else []
        ink = ink or next((w for w in reversed(words) if w), "")   # the last one is on top, shadows come first
        style = styles.get(style.get("parent"))
    if not ink and title:
        ink = "#ffffff" if is_dark(title) else "#000000"
    return {"name": root.findtext("info/name") or theme.name, "title": title, "title_text": ink}


def read_xfwm4(folder, desktop) -> dict: #vers 1
    """xfwm4 theme folder (the one holding themerc); desktop colours stand in for the ones it borrows."""
    folder = Path(folder)
    rc = _ini((folder / "themerc").read_text(encoding="utf-8", errors="replace")).get("", {})
    title = ""
    for name in ("title-3-active", "title-1-active", "title-2-active"):
        for kind in (".png", ".xpm", ".svg"):
            image = folder / (name + kind)
            if title or not image.is_file():
                continue
            if kind == ".xpm" and re.search(r"\bs active_\w+", image.read_text(errors="replace")):
                title = css_color(rc.get("active_color_1"), {}) or desktop.get("highlight", "")   # coloured by xfwm4
            else:
                title = average_color(image)
    ink = css_color(rc.get("active_text_color"), {})
    return {"name": folder.parent.name, "title": title or css_color(rc.get("active_color_1"), {}), "title_text": ink}


def read_emerald(path) -> dict: #vers 1
    """Emerald theme (.emerald archive or its theme.ini)."""
    path = Path(path)
    if path.name == "theme.ini":
        text, name = path.read_text(encoding="utf-8", errors="replace"), path.parent.name
    else:
        with tarfile.open(path) as pack:
            member = next(m for m in pack.getmembers() if os.path.basename(m.name) == "theme.ini" and m.isfile())
            text, name = pack.extractfile(member).read().decode("utf-8", "replace"), path.stem
    ini = _ini(text)
    style = ini.get(ini.get("engine", {}).get("engine", "") + "_settings", {})
    bar = ini.get("titlebar", {})
    inner, outer = (css_color(style.get(f"active_title_{side}"), {}) for side in ("inner", "outer"))
    middle = css_color(style.get("active_title_middle"), {})
    return {"name": name, "title": middle or (mix(inner, outer, 0.5) if inner and outer else inner or outer),
            "title_text": css_color(bar.get("active_text") or style.get("active_text"), {})}


# - Any theme

def read_theme(engine, path, desktop=None) -> dict: #vers 1
    """Parts of one theme; ValueError with a plain reason if it has no colours to use.
    desktop: parts of the theme in use, for window borders that borrow the desktop's colours."""
    if engine in ("Metacity / Marco", "xfwm4"):
        found = (read_metacity if engine == "Metacity / Marco" else read_xfwm4)(path, desktop or {})
    else:
        found = {"KDE / Plasma": read_kde, "Kvantum": read_kvantum, "Qt (qt5ct / qt6ct)": read_qtct, "GTK": read_gtk,
                 "Oomox": read_oomox, "Emerald": read_emerald}[engine](path)
    parts = {k: v for k, v in found.items() if v}
    if engine in BORDER_ENGINES:
        if "title" not in parts:
            raise ValueError("no title bar colour found")
    elif "window" not in parts or not ("window_text" in parts or "text" in parts):
        raise ValueError("no window colours found")
    return parts


def guess_engine(path) -> tuple: #vers 1
    """(engine, path to read) for a file or folder the user picked; engine '' if unknown."""
    path = Path(path)
    if path.is_dir():
        for name, engine in (("themerc", "xfwm4"), ("theme.ini", "Emerald")):
            if (path / name).is_file():
                return engine, path if engine == "xfwm4" else path / name
        if any((path / sub).is_dir() for sub in ("gtk-2.0", "gtk-3.0", "gtk-3.20", "gtk-4.0")):
            return "GTK", path
        if (path / "xfwm4" / "themerc").is_file():
            return "xfwm4", path / "xfwm4"
        for pattern, engine in (("*.kvconfig", "Kvantum"), ("metacity-1/metacity-theme-*.xml", "Metacity / Marco"),
                                ("colors", "KDE / Plasma")):
            found = sorted(path.glob(pattern))
            if found:
                return engine, found[-1]
        return "", path
    if path.suffix == ".json":
        return "App Settings", path
    if path.suffix == ".emerald" or path.name == "theme.ini":
        return "Emerald", path
    if path.suffix == ".kvconfig":
        return "Kvantum", path
    if path.name == "themerc":
        return "xfwm4", path.parent
    if path.name.startswith("metacity-theme") and path.suffix == ".xml":
        return "Metacity / Marco", path
    if path.name in ("gtk.css", "gtkrc", "index.theme"):
        return "GTK", path.parent if path.name == "index.theme" else path.parent.parent
    text = path.read_bytes()[:200000].decode("utf-8", "replace")
    if "[Colors:Window]" in text:
        return "KDE / Plasma", path
    if "[ColorScheme]" in text and "active_colors" in text:
        return "Qt (qt5ct / qt6ct)", path
    return ("Oomox", path) if re.search(r"^BG=", text, re.M) and re.search(r"^SEL_BG=", text, re.M) else ("", path)


def find_themes(home=None, roots=None) -> list: #vers 1
    """[(engine, name, path)] of the themes installed on this computer."""
    home = Path(home or Path.home())
    data = [Path(p) for p in roots] if roots else [home / ".local/share", Path("/usr/local/share"), Path("/usr/share")]
    config = Path(os.environ.get("XDG_CONFIG_HOME") or home / ".config")
    found = {}

    def add(engine, name, path): #vers 1
        found.setdefault((engine, name), path)           # the user's own copy comes first
    for base in data:
        for path in sorted(base.glob("color-schemes/*.colors")):
            add("KDE / Plasma", path.stem, path)
        for path in sorted(base.glob("plasma/desktoptheme/*/colors")):
            add("KDE / Plasma", f"{path.parent.name} (Plasma style)", path)
        for path in sorted(base.glob("qt[56]ct/colors/*.conf")):
            add("Qt (qt5ct / qt6ct)", path.stem, path)
        for path in sorted(base.glob("Kvantum/*/*.kvconfig")):
            add("Kvantum", path.stem, path)
    for path in sorted(config.glob("Kvantum/*/*.kvconfig")):
        add("Kvantum", path.stem, path)
    for path in sorted(config.glob("qt[56]ct/colors/*.conf")):
        add("Qt (qt5ct / qt6ct)", path.stem, path)
    for base in (config / "oomox/colors", Path("/opt/oomox/colors"), Path("/usr/share/oomox/colors")):
        for path in sorted(p for p in base.glob("**/*") if p.is_file()):
            if guess_engine(path)[0] == "Oomox":
                add("Oomox", path.name, path)
    for folder in [home / ".themes"] + [base / "themes" for base in data]:
        for theme in sorted(p for p in folder.glob("*") if p.is_dir()):
            if any((theme / sub / name).is_file() for sub, name in (("gtk-3.0", "gtk.css"), ("gtk-4.0", "gtk.css"),
                                                                   ("gtk-2.0", "gtkrc"))):
                add("GTK", theme.name, theme)
            borders = sorted(theme.glob("metacity-1/metacity-theme-*.xml"))
            if borders:
                add("Metacity / Marco", theme.name, borders[-1])
            if (theme / "xfwm4" / "themerc").is_file():
                add("xfwm4", theme.name, theme / "xfwm4")
    for path in sorted((home / ".emerald" / "themes").glob("*/theme.ini")) + [home / ".emerald/theme/theme.ini"]:
        if path.is_file():
            add("Emerald", path.parent.name, path)
    return [(engine, name, path) for (engine, name), path in found.items()]


def theme_from_parts(parts, engine, under=None) -> dict: #vers 1
    """App Settings theme from parts; under is the theme a window border theme is laid over."""
    from apps.utils.app_settings_system import _readable_text
    if engine in BORDER_ENGINES:
        theme = copy.deepcopy(under or {"colors": {}})
        title = parts["title"]
        theme["colors"].update({"titlebar_bg": title, "gadgetbar_bg": title})
        ink = _readable_text(title, parts.get("title_text") or ("#ffffff" if is_dark(title) else "#000000"))
        theme["colors"].update({"titlebar_text": ink, "gadgetbar_text": ink})
        theme.update({"name": f"{theme.get('name', 'Theme')} with {parts['name']} borders",
                      "description": f"Title bar colours from the {engine} theme {parts['name']}"})
        return theme
    p = dict(parts)
    p.setdefault("window_text", p.get("text", ""))
    p.setdefault("text", p["window_text"])
    window, ink, dark = p["window"], p["window_text"], is_dark(p["window"])
    base = p.setdefault("base", mix("#000000" if dark else "#ffffff", window, 0.3))
    p.setdefault("base_alt", mix(p["text"], base, 0.05))
    button = p.setdefault("button", mix("#ffffff", window, 0.1 if dark else 0.4))
    p.setdefault("button_text", ink)
    light = p.setdefault("highlight", p.get("accent") or ("#3d7eaa" if dark else "#3584e4"))
    p.setdefault("highlight_text", "#ffffff" if is_dark(light) else "#000000")
    accent = p.get("accent") or light
    if abs(QColor(accent).lightness() - QColor(window).lightness()) < 24:
        accent = light                                   # an accent that can't be seen on the window
    border = p.get("border") or mix(ink, window, 0.22)
    hover = mix(accent, button, 0.25)
    pressed = mix(accent, button, 0.45)
    title = p.get("title") or window
    title_ink = _readable_text(title, p.get("title_text") or ink)
    good, warn, bad = (p.get(k) or d for k, d in (("good", "#4caf50"), ("warn", "#ff9800"), ("bad", "#f44336")))
    toolbar = p.get("toolbar") or window
    colors = {
        "bg_primary": window, "bg_secondary": base, "bg_tertiary": p["base_alt"], "panel_bg": window,
        "text_primary": ink, "text_secondary": p.get("dim_text") or mix(ink, window, 0.7), "text_accent": p.get("link") or accent,
        "accent_primary": accent, "accent_secondary": p.get("hover") or mix(accent, ink, 0.75), "border": border,
        "button_normal": button, "button_hover": hover, "button_pressed": pressed, "button_text_color": p["button_text"],
        "button_text_hover": p["button_text"], "button_text_pressed": p["button_text"],
        "selection_background": light, "selection_text": p["highlight_text"], "menu_highlight_bg": light,
        "menu_highlight_text": p["highlight_text"], "table_row_even": base, "table_row_odd": p["base_alt"],
        "alternate_row": p["base_alt"], "grid": mix(border, base, 0.6), "success": good, "warning": warn, "error": bad,
        "action_import": good, "action_export": accent, "action_remove": bad, "action_update": warn,
        "action_convert": mix(accent, bad, 0.5), "pin_default": mix(ink, window, 0.45), "pin_highlight": accent,
        "panel_entries": p["base_alt"], "panel_filter": p["base_alt"], "toolbar_bg": toolbar, "ribbon_bg": toolbar,
        "titlebar_bg": title, "titlebar_text": title_ink, "gadgetbar_bg": title,
        "gadgetbar_text": title_ink, "splitter_color_background": border,
        "splitter_color_shine": mix("#ffffff", border, 0.25), "splitter_color_shadow": mix("#000000", border, 0.25),
        "scrollbar_background": base, "scrollbar_handle": border, "scrollbar_handle_hover": hover,
        "scrollbar_handle_pressed": accent, "scrollbar_border": border,
        "panel_fill_a": window, "panel_fill_b": mix(accent, window, 0.12), "panel_grad_stop1": window,
        "panel_grad_stop2": mix(accent, window, 0.16), "panel_grad_stop3": window, "panel_pattern_dark": window,
        "panel_pattern_light": mix(ink, window, 0.08), "hero_gradient_dark_start": mix(accent, "#000000", 0.6),
        "hero_gradient_dark_end": accent, "hero_gradient_light_start": accent,
        "hero_gradient_light_end": mix(accent, "#ffffff", 0.7), "window_bg": window, "window_text": ink, "base": base,
        "alternate_base": p["base_alt"], "tooltip_bg": p.get("tooltip") or base,
        "tooltip_text": p.get("tooltip_text") or p["text"],
        "placeholder_text": p.get("placeholder") or mix(p["text"], base, 0.5),
        "disabled_text": p.get("disabled") or mix(ink, window, 0.5), "viewport_bg": base, "viewport_text": p["text"]}
    if p.get("menu"):
        colors["menu_bg"] = p["menu"]
    name = p["name"]
    return {"name": name, "description": f"Imported from {engine}", "category": "Dark Themes" if dark else "Light Themes",
            "author": f"{engine} theme", "version": "1.0", "panel_effect_type": "none", "colors": colors}


def parts_from_theme(theme) -> dict: #vers 1
    """Parts of an App Settings theme, for export; left-out colours follow as they do on screen."""
    from apps.utils.app_settings_system import _disabled_color, followed_color
    c = theme["colors"]

    def get(key): #vers 1
        return QColor(followed_color(c, key)).name()
    parts = {"window": get("bg_primary"), "window_alt": get("panel_bg"), "window_text": get("text_primary"),
             "dim_text": c.get("text_secondary") or get("text_primary"), "base": get("bg_secondary"),
             "base_alt": c.get("table_row_odd") or c.get("alternate_row") or get("alternate_base"),
             "text": get("text_primary"), "button": get("button_normal"), "button_text": get("text_primary"),
             "button_hover": c.get("button_hover") or get("button_normal"),
             "button_pressed": c.get("button_pressed") or get("button_normal"),
             "highlight": c.get("selection_background") or c.get("accent_primary") or "#3584e4",
             "highlight_text": c.get("selection_text") or "#ffffff", "accent": c.get("accent_primary") or "#3584e4",
             "hover": c.get("accent_secondary") or c.get("accent_primary") or "#3584e4",
             "link": c.get("text_accent") or c.get("accent_primary") or "#3584e4", "border": c.get("border") or "#888888",
             "tooltip": get("tooltip_bg"), "tooltip_text": get("tooltip_text"), "toolbar": get("toolbar_bg"),
             "title": get("gadgetbar_bg"), "title_text": get("gadgetbar_text"), "menu": get("menu_bg"),
             "disabled": _disabled_color(c), "placeholder": c.get("placeholder_text") or _disabled_color(c),
             "good": c.get("success") or "#4caf50", "warn": c.get("warning") or "#ff9800", "bad": c.get("error") or "#f44336"}
    return {"name": str(theme.get("name", "Theme")), **{k: QColor(v).name() for k, v in parts.items()}}
