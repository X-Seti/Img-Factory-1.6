#this belongs in apps/utils/depends/appsys_gadgets.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - App Settings window gadgets

"""
Window gadgets - the [_] [ ] [X] buttons on a window's title bar.
Keeps a library of gadget sets, draws the built-in styles (Plastik, Flat, Amiga),
takes gadgets from Aurorae and Emerald themes, and gives any Aurorae theme new gadgets.
"""

##Methods list -
# aurorae_folders
# delete_set
# export_set
# find_aurorae_themes
# gadget_files
# gadget_pictures
# import_aurorae
# import_emerald
# import_gadgets
# import_pack
# install_theme
# library_folder
# list_sets
# read_aurorae
# _rgb_text
# set_info
# style_svg
# swap_gadgets
# _write_rc

import base64
import configparser
import io
import json
import os
import re
import shutil
import subprocess
import tarfile
from pathlib import Path

from apps.utils.depends.appsys_theme_write import safe_name

BUTTONS = ("close", "minimize", "maximize", "restore", "alldesktops", "keepabove", "keepbelow", "shade", "help")
STATES = ("active", "hover", "pressed", "inactive", "hover-inactive", "pressed-inactive",
          "deactivated", "deactivated-inactive")
# Aurorae keys for gadgets wider or narrower than ButtonWidth
WIDTH_KEYS = {"minimize": "ButtonWidthMinimize", "maximize": "ButtonWidthMaximizeRestore",
              "restore": "ButtonWidthMaximizeRestore", "close": "ButtonWidthClose", "alldesktops": "ButtonWidthAllDesktops",
              "keepabove": "ButtonWidthKeepAbove", "keepbelow": "ButtonWidthKeepBelow", "shade": "ButtonWidthShade",
              "help": "ButtonWidthHelp"}
STYLES = ("Plastik", "Flat", "Amiga")                    # drawn here, coloured to suit each theme

# Emerald button pictures and the Aurorae gadget each one becomes
EMERALD_BUTTONS = {"close": "close", "min": "minimize", "max": "maximize", "restore": "restore", "help": "help",
                   "shade": "shade", "above": "keepabove", "sticky": "alldesktops"}

# Glyphs on a 16 x 16 grid. {c} ink, {l} light, {b} fill behind the glyph
_GLYPHS = {
    "Plastik": {
        "close": '<path d="M4.5 4.5 L11.5 11.5 M11.5 4.5 L4.5 11.5" stroke="{c}" stroke-width="2.2" fill="none" stroke-linecap="square"/>',
        "minimize": '<rect x="4" y="10.5" width="8" height="2" fill="{c}"/>',
        "maximize": '<rect x="4.5" y="4.5" width="7" height="7" stroke="{c}" fill="none"/><rect x="4" y="4" width="8" height="2" fill="{c}"/>',
        "restore": '<rect x="6.5" y="3.5" width="6" height="6" stroke="{c}" fill="none"/><rect x="6" y="3" width="7" height="2" fill="{c}"/>'
                   '<rect x="3.5" y="6.5" width="6" height="6" stroke="{c}" fill="none"/><rect x="3" y="6" width="7" height="2" fill="{c}"/>',
        "alldesktops": '<rect x="6" y="6" width="4" height="4" fill="{c}"/>',
        "keepabove": '<path d="M8 4 L12 9 L4 9 Z" fill="{c}"/><rect x="4" y="11" width="8" height="1.5" fill="{c}"/>',
        "keepbelow": '<path d="M8 12 L12 7 L4 7 Z" fill="{c}"/><rect x="4" y="3.5" width="8" height="1.5" fill="{c}"/>',
        "shade": '<rect x="4" y="4" width="8" height="2" fill="{c}"/><path d="M8 7.5 L11.5 11.5 L4.5 11.5 Z" fill="{c}"/>',
        "help": '<path d="M5.5 6 Q5.5 3.5 8 3.5 Q10.5 3.5 10.5 6 Q10.5 7.5 8 8.5 L8 10" stroke="{c}" stroke-width="1.8" fill="none"/>'
                '<rect x="7.1" y="11" width="1.8" height="1.8" fill="{c}"/>',
    },
    "Flat": {
        "close": '<path d="M5 5 L11 11 M11 5 L5 11" stroke="{c}" stroke-width="1.4" fill="none"/>',
        "minimize": '<path d="M4.5 8.5 H11.5" stroke="{c}" stroke-width="1.4"/>',
        "maximize": '<rect x="4.5" y="4.5" width="7" height="7" stroke="{c}" stroke-width="1.2" fill="none"/>',
        "restore": '<path d="M6.5 4.5 H11.5 V9.5" stroke="{c}" stroke-width="1.2" fill="none"/>'
                   '<rect x="4.5" y="6.5" width="5" height="5" stroke="{c}" stroke-width="1.2" fill="none"/>',
        "alldesktops": '<circle cx="8" cy="8" r="2.2" fill="{c}"/>',
        "keepabove": '<path d="M4.5 10 L8 6 L11.5 10" stroke="{c}" stroke-width="1.4" fill="none"/>',
        "keepbelow": '<path d="M4.5 6 L8 10 L11.5 6" stroke="{c}" stroke-width="1.4" fill="none"/>',
        "shade": '<path d="M4.5 5.5 H11.5 M4.5 10 L8 7 L11.5 10" stroke="{c}" stroke-width="1.4" fill="none"/>',
        "help": '<path d="M6 6.2 Q6 4.5 8 4.5 Q10 4.5 10 6.2 Q10 7.5 8 8.3 L8 9.5" stroke="{c}" stroke-width="1.4" fill="none"/>'
                '<circle cx="8" cy="11.5" r="0.9" fill="{c}"/>',
    },
    "Amiga": {                                           # Workbench: close box, zoom, depth
        "close": '<rect x="5.5" y="5.5" width="5" height="5" fill="{l}" stroke="{c}"/><rect x="7" y="7" width="2" height="2" fill="{c}"/>',
        "minimize": '<rect x="3.5" y="3.5" width="7" height="6" fill="{c}" stroke="{c}"/><rect x="5.5" y="6.5" width="7" height="6" fill="{l}" stroke="{c}"/>',
        "maximize": '<rect x="3.5" y="3.5" width="9" height="9" fill="{l}" stroke="{c}"/><rect x="3.5" y="3.5" width="4" height="4" fill="{c}" stroke="{c}"/>',
        "restore": '<rect x="3.5" y="3.5" width="9" height="9" fill="{l}" stroke="{c}"/><rect x="8.5" y="8.5" width="4" height="4" fill="{c}" stroke="{c}"/>',
        "alldesktops": '<rect x="5.5" y="5.5" width="5" height="5" fill="{c}"/>',
        "keepabove": '<rect x="5.5" y="3.5" width="7" height="6" fill="{l}" stroke="{c}"/><rect x="3.5" y="6.5" width="7" height="6" fill="{c}" stroke="{c}"/>',
        "keepbelow": '<rect x="3.5" y="6.5" width="7" height="6" fill="{c}" stroke="{c}"/><rect x="5.5" y="3.5" width="7" height="6" fill="{l}" stroke="{c}"/>',
        "shade": '<rect x="3.5" y="3.5" width="9" height="3" fill="{c}" stroke="{c}"/><rect x="3.5" y="6.5" width="9" height="6" fill="{l}" stroke="{c}"/>',
        "help": '<path d="M6 6.2 Q6 4.5 8 4.5 Q10 4.5 10 6.2 Q10 7.5 8 8.3 L8 9.5" stroke="{c}" stroke-width="1.6" fill="none"/>'
                '<rect x="7.2" y="10.8" width="1.6" height="1.6" fill="{c}"/>',
    },
}

# Plastik surfaces: (top shine, bottom shine, edge darkness, glyph opacity)
_PLASTIK = {"active": (0.45, 0.10, 0.45, 1.0), "hover": (0.70, 0.30, 0.55, 1.0), "pressed": (0.05, 0.30, 0.60, 1.0),
            "inactive": (0.30, 0.05, 0.30, 0.6), "hover-inactive": (0.60, 0.25, 0.45, 0.9),
            "pressed-inactive": (0.05, 0.25, 0.50, 0.9), "deactivated": (0.20, 0.05, 0.25, 0.3),
            "deactivated-inactive": (0.15, 0.05, 0.20, 0.25)}


def _rgb_text(text, default) -> str: #vers 1
    """'r,g,b[,a]' from an Aurorae rc as #rrggbb."""
    try:
        r, g, b = [int(v) for v in str(text).split(",")[:3]]
        return "#%02x%02x%02x" % (r, g, b)
    except ValueError:
        return default


def style_svg(style, button, size, ink="#ffffff") -> str: #vers 1
    """One Aurorae gadget file in a built-in style, every state side by side."""
    s = size / 16.0
    light = "#000000" if ink.lower() > "#808080" and style != "Amiga" else "#ffffff"
    glyph = _GLYPHS[style][button]
    parts = []
    for i, state in enumerate(STATES):
        x, inactive = i * (size + 4), "inactive" in state
        if style == "Plastik":
            top, bottom, edge, alpha = _PLASTIK[state]
            tint = "#000000" if state.startswith("pressed") else "#ffffff"
            surface = (f'<linearGradient id="g{i}" x1="0" y1="0" x2="0" y2="1">'
                       f'<stop offset="0" stop-color="{tint}" stop-opacity="{top}"/>'
                       f'<stop offset="1" stop-color="{tint}" stop-opacity="{bottom}"/></linearGradient>'
                       f'<rect x="0.5" y="0.5" width="{size - 1}" height="{size - 1}" rx="{2 * s:.2f}" '
                       f'fill="url(#g{i})" stroke="#000000" stroke-opacity="{edge}"/>'
                       f'<rect x="1.5" y="1.5" width="{size - 3}" height="{size - 3}" rx="{1.5 * s:.2f}" '
                       f'fill="none" stroke="#ffffff" stroke-opacity="{top * 0.6:.2f}"/>')
            drawn = (f'<g transform="translate(0.7,0.7)" opacity="0.5">{glyph.format(c=light, l=light, b="none")}</g>'
                     + glyph.format(c=ink, l=light, b="none"))
        elif style == "Flat":
            alpha = 0.3 if state.startswith("deactivated") else 0.55 if inactive else 1.0
            hot = state.startswith(("hover", "pressed"))
            back = "#e04040" if button == "close" and hot else ink
            shine = (0.85 if button == "close" else 0.18 if state.startswith("hover") else 0.30) if hot else 0
            surface = f'<rect width="{size}" height="{size}" rx="{3 * s:.2f}" fill="{back}" fill-opacity="{shine}"/>'
            drawn = glyph.format(c="#ffffff" if button == "close" and hot else ink, l=light, b="none")
        else:
            pressed = state.startswith("pressed")
            alpha = 0.35 if state.startswith("deactivated") else 0.7 if inactive else 1.0
            fill = 0.25 if state.startswith("hover") else 0
            hi, lo = ("#000000", "#ffffff") if pressed else ("#ffffff", "#000000")
            surface = (f'<rect width="{size}" height="{size}" fill="#ffffff" fill-opacity="{fill}"/>'
                       f'<path d="M0.5 {size - 0.5} V0.5 H{size - 0.5}" stroke="{hi}" fill="none"/>'
                       f'<path d="M0.5 {size - 0.5} H{size - 0.5} V0.5" stroke="{lo}" fill="none"/>')
            drawn = glyph.format(c="#000000", l="#ffffff", b="none")
        parts.append(f'<g id="{state}-center" transform="translate({x},0)" opacity="{alpha}">'
                     f'<rect width="{size}" height="{size}" fill="none"/>{surface}'
                     f'<g transform="scale({s:.4f})">{drawn}</g></g>')
    width = len(STATES) * (size + 4)
    return (f'<?xml version="1.0" encoding="UTF-8"?>\n<svg xmlns="http://www.w3.org/2000/svg" '
            f'width="{width}" height="{size}" viewBox="0 0 {width} {size}">' + "".join(parts) + "</svg>\n")


# - Where things live

def aurorae_folders() -> list: #vers 1
    """Aurorae theme folders: your own first, then the system's."""
    data = Path(os.environ.get("XDG_DATA_HOME") or Path.home() / ".local/share")
    return [data / "aurorae/themes", Path("/usr/share/aurorae/themes"), Path("/usr/local/share/aurorae/themes")]


def library_folder() -> Path: #vers 1
    """Your imported gadget sets."""
    data = Path(os.environ.get("XDG_DATA_HOME") or Path.home() / ".local/share")
    folder = data / "app-settings-system/gadgets"
    folder.mkdir(parents=True, exist_ok=True)
    return folder


def find_aurorae_themes() -> list: #vers 1
    """[(name, folder)] of every SVG Aurorae theme on this computer, yours hiding system ones of the same name."""
    found = {}
    for root in aurorae_folders():
        if root.is_dir():
            for folder in sorted(root.iterdir()):
                if (folder / f"{folder.name}rc").is_file() and folder.name not in found:
                    found[folder.name] = folder
    return sorted(found.items(), key=lambda item: item[0].lower())


def read_aurorae(folder) -> dict: #vers 1
    """Layout and colours of an Aurorae theme."""
    folder = Path(folder)
    rc = configparser.ConfigParser(strict=False, interpolation=None)
    rc.optionxform = str
    rc.read(folder / f"{folder.name}rc", encoding="utf-8")
    layout = {k: v for k, v in rc.items("Layout")} if rc.has_section("Layout") else {}
    general = {k: v for k, v in rc.items("General")} if rc.has_section("General") else {}

    def number(key, default):
        try:
            return int(float(layout.get(key, default)))
        except ValueError:
            return default
    widths = {b: number(key, 0) for b, key in WIDTH_KEYS.items() if key in layout}
    return {"name": folder.name, "folder": folder, "layout": layout, "general": general, "widths": widths,
            "title_height": number("TitleHeight", 18), "button_width": number("ButtonWidth", 18),
            "button_height": number("ButtonHeight", 18), "button_spacing": number("ButtonSpacing", 2),
            "text": _rgb_text(general.get("ActiveTextColor"), "#ffffff"),
            "inactive_text": _rgb_text(general.get("InactiveTextColor"), "#a0a0a0")}


def gadget_files(folder) -> dict: #vers 1
    """{gadget: file} of the gadget pictures in a folder."""
    found = {}
    for button in BUTTONS:
        for ext in (".svg", ".svgz"):
            if (Path(folder) / f"{button}{ext}").is_file():
                found[button] = Path(folder) / f"{button}{ext}"
                break
    return found


def gadget_pictures(set_name, theme=None) -> tuple: #vers 1
    """({gadget: svg bytes}, width, height, spacing, {gadget: own width}) of a set, built-in styles drawn to suit theme."""
    info = set_info(set_name)
    if "style" in info:
        size = max(12, min(20, theme["title_height"])) if theme else 18
        ink = theme["text"] if theme else "#ffffff"
        return ({b: style_svg(info["style"], b, size, ink).encode() for b in BUTTONS},
                size, size, 1 if info["style"] == "Amiga" else 2, {})
    return ({b: p.read_bytes() for b, p in info["files"].items()}, info["width"], info["height"], info["spacing"],
            info.get("widths", {}))


# - The library

def list_sets() -> list: #vers 1
    """Built-in styles, then your imported sets."""
    sets = [{"name": style, "style": style, "source": "Built in"} for style in STYLES]
    for folder in sorted(library_folder().iterdir(), key=lambda p: p.name.lower()):
        if (folder / "gadgets.json").is_file():
            sets.append(set_info(folder.name))
    return sets


def set_info(name) -> dict: #vers 1
    """One gadget set: built-in style or a folder in the library."""
    if name in STYLES:
        return {"name": name, "style": name, "source": "Built in"}
    folder = library_folder() / name
    info = json.loads((folder / "gadgets.json").read_text(encoding="utf-8"))
    info.update(name=name, folder=folder, files=gadget_files(folder))
    return info


def delete_set(name): #vers 1
    """Remove an imported set (built-in styles stay)."""
    if name not in STYLES:
        shutil.rmtree(library_folder() / name)


def import_aurorae(folder, name=None) -> str: #vers 1
    """Take the gadgets of an Aurorae theme into the library."""
    theme = read_aurorae(folder)
    files = gadget_files(folder)
    if not files:
        raise ValueError(f"{theme['name']} has no gadget pictures")
    name = safe_name(name or theme["name"])
    out = library_folder() / name
    shutil.rmtree(out, ignore_errors=True)
    out.mkdir(parents=True)
    for path in files.values():
        shutil.copy(path, out / path.name)
    (out / "gadgets.json").write_text(json.dumps(
        {"source": f"Aurorae theme {theme['name']}", "width": theme["button_width"],
         "height": theme["button_height"], "spacing": theme["button_spacing"], "widths": theme["widths"]},
        indent=1), encoding="utf-8")
    return name


def import_emerald(path, name=None) -> str: #vers 1
    """Take the button pictures of an Emerald theme (.emerald file or theme folder) into the library."""
    from PIL import Image
    path = Path(path)
    pictures = {}
    if path.is_dir() or path.name == "theme.ini":
        folder = path if path.is_dir() else path.parent
        for file in folder.glob("buttons.*.png"):
            pictures[file.name] = file.read_bytes()
        default = folder.name
    else:
        with tarfile.open(path) as pack:
            for member in pack.getmembers():
                base = os.path.basename(member.name)
                if member.isfile() and base.startswith("buttons.") and base.endswith(".png"):
                    pictures[base] = pack.extractfile(member).read()
        default = path.stem
    name = safe_name(name or default)
    out = library_folder() / name
    shutil.rmtree(out, ignore_errors=True)
    out.mkdir(parents=True)
    states = ("active", "hover", "pressed", "inactive", "hover-inactive", "pressed-inactive")
    widths, height = {}, 0
    for emerald, button in EMERALD_BUTTONS.items():
        data = pictures.get(f"buttons.{emerald}.png")
        if not data:
            continue
        strip = Image.open(io.BytesIO(data)).convert("RGBA")
        frames = 6 if strip.width % 6 == 0 or strip.width % 3 else 3      # Emerald strips hold 6 states, older ones 3
        w, h = strip.width // frames, strip.height
        widths[button] = w
        height = max(height, h)
        cells = []
        for i, state in enumerate(states):
            frame = strip.crop(((i % frames) * w, 0, (i % frames) * w + w, h))
            buffer = io.BytesIO()
            frame.save(buffer, "PNG")
            picture = base64.b64encode(buffer.getvalue()).decode()
            dim = ' opacity="0.6"' if i >= frames else ""
            cells.append(f'<g id="{state}-center" transform="translate({i * (w + 4)},0)"{dim}>'
                         f'<rect width="{w}" height="{h}" fill="none"/>'
                         f'<image width="{w}" height="{h}" xlink:href="data:image/png;base64,{picture}"/></g>')
        full = len(states) * (w + 4)
        (out / f"{button}.svg").write_text(
            '<?xml version="1.0" encoding="UTF-8"?>\n<svg xmlns="http://www.w3.org/2000/svg" '
            f'xmlns:xlink="http://www.w3.org/1999/xlink" width="{full}" height="{h}" viewBox="0 0 {full} {h}">'
            + "".join(cells) + "</svg>\n", encoding="utf-8")
    if not widths:
        shutil.rmtree(out)
        raise ValueError(f"{path.name} has no button pictures")
    (out / "gadgets.json").write_text(json.dumps(
        {"source": f"Emerald theme {default}", "width": min(widths.values()), "height": height, "spacing": 0,
         "widths": widths}, indent=1),
        encoding="utf-8")
    return name


def import_pack(path) -> str: #vers 1
    """Take a gadget set saved with export_set back into the library."""
    with tarfile.open(path) as pack:
        members = [m for m in pack.getmembers() if m.isfile()]
        info = next(m for m in members if os.path.basename(m.name) == "gadgets.json")
        name = safe_name(os.path.dirname(info.name) or Path(path).name.split(".")[0])
        out = library_folder() / name
        shutil.rmtree(out, ignore_errors=True)
        out.mkdir(parents=True)
        for member in members:
            base = os.path.basename(member.name)
            if base == "gadgets.json" or re.fullmatch(r"\w+\.svgz?", base):
                (out / base).write_bytes(pack.extractfile(member).read())
    return name


def import_gadgets(path, name=None) -> str: #vers 1
    """Import from an Aurorae theme folder, an Emerald theme or an exported gadget set."""
    path = Path(path)
    if path.is_dir() and (path / f"{path.name}rc").is_file():
        return import_aurorae(path, name)
    if path.suffix == ".emerald" or path.name == "theme.ini" or (path.is_dir() and (path / "theme.ini").is_file()):
        return import_emerald(path, name)
    if path.name.endswith((".tar.gz", ".tgz", ".tar")):
        return import_pack(path)
    raise ValueError(f"{path.name} is not an Aurorae theme, Emerald theme or gadget set")


def export_set(name, target, theme=None) -> Path: #vers 1
    """Save a gadget set as a .tar.gz others can import. Built-in styles are drawn for theme, if given."""
    target = Path(target)
    if not target.name.endswith((".tar.gz", ".tgz")):
        target = target.with_name(target.name + ".tar.gz")
    info = set_info(name)
    with tarfile.open(target, "w:gz") as pack:
        def add(file_name, data):
            item = tarfile.TarInfo(f"{name}/{file_name}")
            item.size = len(data)
            pack.addfile(item, io.BytesIO(data))
        if "style" in info:
            size = max(12, min(20, theme["title_height"])) if theme else 18
            ink = theme["text"] if theme else "#ffffff"
            for button in BUTTONS:
                add(f"{button}.svg", style_svg(info["style"], button, size, ink).encode())
            meta = {"source": f"{name} style", "width": size, "height": size, "spacing": 2}
        else:
            for path in info["files"].values():
                add(path.name, path.read_bytes())
            meta = {k: info.get(k, {}) for k in ("source", "width", "height", "spacing", "widths")}
        add("gadgets.json", json.dumps(meta, indent=1).encode())
    return target


# - Giving a theme new gadgets

def _write_rc(path, values, remove=()): #vers 1
    """Change [Layout] keys of an Aurorae rc, keeping everything else as it was."""
    text = path.read_text(encoding="utf-8")
    for pattern in remove:
        text = re.sub(rf"(?m)^{pattern}=.*\n?", "", text)
    for key, value in values.items():
        if re.search(rf"(?m)^{key}=", text):
            text = re.sub(rf"(?m)^{key}=.*$", f"{key}={value}", text)
        elif "[Layout]" in text:
            text = text.replace("[Layout]\n", f"[Layout]\n{key}={value}\n", 1)
        else:
            text += f"\n[Layout]\n{key}={value}\n"
    path.write_text(text, encoding="utf-8")


def swap_gadgets(theme_folder, set_name, new_name, target_root=None, tune=None) -> Path: #vers 1
    """Copy an Aurorae theme under a new name with the gadgets of a set.
    tune: [Layout] values chosen by hand (ButtonWidth, ButtonMarginTop, TitleEdgeLeft and so on)."""
    theme = read_aurorae(theme_folder)
    info = set_info(set_name)
    new_name = safe_name(new_name)
    out = Path(target_root or aurorae_folders()[0]) / new_name
    if out.resolve() == Path(theme_folder).resolve():
        raise ValueError("Pick a new name: the theme would replace itself")
    shutil.rmtree(out, ignore_errors=True)
    shutil.copytree(theme_folder, out, ignore=shutil.ignore_patterns(
        *[f"{b}.svg*" for b in BUTTONS]))
    (out / f"{theme['name']}rc").rename(out / f"{new_name}rc")
    for meta in ("metadata.desktop", "metadata.json"):
        path = out / meta
        if path.is_file():
            text = path.read_text(encoding="utf-8")
            text = re.sub(r"(?m)^(Name|X-KDE-PluginInfo-Name)=.*$", rf"\g<1>={new_name}", text)
            text = re.sub(r'("(Id|Name)"\s*:\s*)"[^"]*"', rf'\g<1>"{new_name}"', text)
            path.write_text(text, encoding="utf-8")
    if "style" in info:
        size = max(12, min(20, theme["title_height"]))
        for button in BUTTONS:
            (out / f"{button}.svg").write_text(style_svg(info["style"], button, size, theme["text"]), encoding="utf-8")
        width = height = size
        spacing, own = (1 if info["style"] == "Amiga" else 2), {}
    else:
        for path in info["files"].values():
            shutil.copy(path, out / path.name)
        width, height, spacing, own = info["width"], info["height"], info["spacing"], info.get("widths", {})
    values = {"ButtonWidth": width, "ButtonHeight": height, "ButtonSpacing": spacing,
              "TitleHeight": max(theme["title_height"], height),
              "ButtonMarginTop": max(0, (theme["title_height"] - height) // 2)}
    values.update({WIDTH_KEYS[b]: w for b, w in own.items() if w})
    values.update(tune or {})
    values["TitleHeight"] = max(theme["title_height"], int(values["ButtonHeight"]))
    _write_rc(out / f"{new_name}rc", values, remove=(r"ButtonWidth[A-Z]\w*",))   # widths of the old gadgets
    return out


def install_theme(name, use_now=False) -> str: #vers 1
    """Ask KWin to load the new theme; with use_now, make it the window decoration. Returns what happened."""
    if use_now:
        tool = shutil.which("kwriteconfig6") or shutil.which("kwriteconfig5")
        if not tool:
            return "Saved. KWin settings tool not found, so pick it in System Settings > Window Decorations."
        for key, value in (("library", "org.kde.kwin.aurorae"), ("theme", f"__aurorae__svg__{name}")):
            subprocess.run([tool, "--file", "kwinrc", "--group", "org.kde.kdecoration2", "--key", key, value], check=True)
    if not shutil.which("dbus-send"):
        return "Saved. Log out and back in to see it."
    result = subprocess.run(["dbus-send", "--session", "--type=method_call", "--dest=org.kde.KWin",
                             "/KWin", "org.kde.KWin.reconfigure"], capture_output=True, text=True)
    if result.returncode:
        return "Saved. KWin is not running, so it will show next time you use Plasma."
    return "Now in use." if use_now else "Saved. Pick it in System Settings > Window Decorations."
