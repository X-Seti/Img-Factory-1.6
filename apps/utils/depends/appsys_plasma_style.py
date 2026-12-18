#this belongs in apps/utils/depends/appsys_plasma_style.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - App Settings Plasma styles (panels, popups, tooltips)

"""
Plasma styles for Plasma 5 and 6: write panels, popups and tooltips in a theme's colours with
see-through, blur and background contrast; read those settings back from any Plasma style.
"""

##Methods list -
# apply_style
# _corner
# _edge
# find_plasma_styles
# frame_svg
# _number
# plasma_folders
# read_plasma_style
# _style_file
# write_plasma_style

import json
import os
import re
import shutil
import subprocess
from pathlib import Path

PANEL_COLORS = ("Window", "Title bar", "Accent")

# What a Plasma style made here looks like; kept in an App Settings theme as "plasma_style"
PLASMA_DEFAULTS = {
    "panel_color": "Window",         # which theme colour the panel is
    "panel_opacity": 0.85,           # normal panel
    "translucent_opacity": 0.55,     # panel when Translucent or Adaptive, with blur behind
    "popup_opacity": 0.92,           # popups, Add Widgets, KRunner, desktop widgets
    "tooltip_opacity": 0.92,
    "radius": 8,                     # corners of popups and tooltips
    "panel_radius": 0,               # corners of the panel (floating panels show them)
    "border": 1,                     # outline width
    "border_opacity": 0.25,
    "shadow": 10,                    # shadow size, 0 for none
    "blur": True,                    # [BlurBehindEffect]
    "contrast": True,                # [ContrastEffect]
    "adaptive": True,                # [AdaptiveTransparency]: opaque when a window is maximised
}

_COLOR_STYLE = """<style id="current-color-scheme" type="text/css">
.ColorScheme-Background {{ color:{back}; }}
.ColorScheme-Text {{ color:{ink}; }}
</style>"""


def _number(value, default):
    try:
        return float(value)
    except (TypeError, ValueError):
        return default


# - Drawing

def _corner(x, y, k, r, b, turn, fill_attr, ink_attr, fill_alpha, ink_alpha) -> str: #vers 1
    """Top-left corner piece of size k, turned to the other corners."""
    t = f'translate({x},{y}) rotate({turn},{k / 2},{k / 2})'
    if r > 0:
        body = f'<path d="M0,{k} V{r} A{r},{r} 0 0 1 {r},0 H{k} V{k} Z" {fill_attr} fill-opacity="{fill_alpha}"/>'
        if b:                                            # outline as a filled ring, so nothing pokes outside the piece
            inner = max(0, r - b)
            body += (f'<path d="M0,{k} V{r} A{r},{r} 0 0 1 {r},0 H{k} V{b} H{r} A{inner},{inner} 0 0 0 {b},{r} V{k} Z" '
                     f'{ink_attr.replace("stroke", "fill")} fill-opacity="{ink_alpha}"/>')
    else:
        body = f'<rect width="{k}" height="{k}" {fill_attr} fill-opacity="{fill_alpha}"/>'
        if b:
            body += (f'<path d="M0,0 H{k} V{b} H{b} V{k} H0 Z" {ink_attr.replace("stroke", "fill")} '
                     f'fill-opacity="{ink_alpha}"/>')
    box = f'<rect width="{k}" height="{k}" fill="#000000" fill-opacity="0"/>'   # exact size for Plasma
    return f'<g transform="{t}">{box}{body}</g>'


def _edge(x, y, k, b, turn, fill_attr, ink_attr, fill_alpha, ink_alpha) -> str: #vers 1
    """Top edge piece, turned to the other sides."""
    body = f'<rect width="{k}" height="{k}" {fill_attr} fill-opacity="{fill_alpha}"/>'
    if b:
        body += f'<rect width="{k}" height="{b}" {ink_attr.replace("stroke", "fill")} fill-opacity="{ink_alpha}"/>'
    box = f'<rect width="{k}" height="{k}" fill="#000000" fill-opacity="0"/>'
    return f'<g transform="translate({x},{y}) rotate({turn},{k / 2},{k / 2})">{box}{body}</g>'


def frame_svg(back, ink, alpha, radius, border, border_alpha, shadow, margin, own_color=None) -> str: #vers 1
    """A Plasma frame: nine pieces, margins, a mask for blur and a soft shadow.
    own_color: a fixed fill instead of the colour scheme's background."""
    r, b = max(0, int(radius)), max(0, int(border))
    k = max(r, b, 2)
    pieces = {"topleft": (0, 0), "topright": (90, 2), "bottomright": (180, 8), "bottomleft": (270, 6)}
    sides = {"top": (0, 1), "right": (90, 5), "bottom": (180, 7), "left": (270, 3)}
    out, step = [], k + 6
    fill_attr = f'fill="{own_color}"' if own_color else 'class="ColorScheme-Background" fill="currentColor"'
    ink_attr = 'class="ColorScheme-Text" stroke="currentColor"'
    for row, (prefix, f_attr, i_attr, f_alpha, i_alpha, bw) in enumerate((
            ("", fill_attr, ink_attr, alpha, border_alpha, b),
            ("mask-", 'fill="#000000"', 'stroke="#000000"', 1, 0, 0))):
        y0 = row * (step * 3 + 10)

        def place(cell):
            return (cell % 3) * step, y0 + (cell // 3) * step
        for name, (turn, cell) in pieces.items():
            x, y = place(cell)
            out.append(f'<g id="{prefix}{name}">' + _corner(x, y, k, r, bw, turn, f_attr, i_attr, f_alpha, i_alpha) + '</g>')
        for name, (turn, cell) in sides.items():
            x, y = place(cell)
            out.append(f'<g id="{prefix}{name}">' + _edge(x, y, k, bw, turn, f_attr, i_attr, f_alpha, i_alpha) + '</g>')
        x, y = place(4)
        out.append(f'<rect id="{prefix}center" x="{x}" y="{y}" width="{k}" height="{k}" {f_attr} fill-opacity="{f_alpha}"/>')
    # content margins
    y0 = 2 * (step * 3 + 10)
    for i, side in enumerate(("top", "bottom", "left", "right")):
        w, h = (1, margin) if side in ("top", "bottom") else (margin, 1)
        out.append(f'<rect id="hint-{side}-margin" x="{i * (margin + 4)}" y="{y0}" width="{w}" height="{h}" fill="none"/>')
    if shadow:
        s, size = int(shadow), int(shadow) + k
        y0 += margin + 10
        start = r / (r + s)                                # the frame's own edge, inside the corner gradient
        out.append(f'<radialGradient id="sc" cx="{s + r}" cy="{s + r}" r="{s + r}" gradientUnits="userSpaceOnUse">'
                   f'<stop offset="{start:.3f}" stop-opacity="0.32"/><stop offset="1" stop-opacity="0"/></radialGradient>'
                   f'<linearGradient id="se" x1="0" y1="{s}" x2="0" y2="0" gradientUnits="userSpaceOnUse">'
                   f'<stop offset="0" stop-opacity="0.32"/><stop offset="1" stop-opacity="0"/></linearGradient>')
        # corner: the piece less the frame's own corner, so see-through frames are not darkened
        hole = (f"M{s},{size} V{s + r} A{r},{r} 0 0 1 {s + r},{s} H{size} V{size} Z" if r
                else f"M{s},{size} V{s} H{size} V{size} Z")
        for i, (name, turn) in enumerate((("topleft", 0), ("topright", 90), ("bottomright", 180), ("bottomleft", 270))):
            x = i * (size + 6)
            out.append(f'<g id="shadow-{name}" transform="translate({x},{y0}) rotate({turn},{size / 2},{size / 2})">'
                       f'<rect width="{size}" height="{size}" fill="#000000" fill-opacity="0"/>'
                       f'<path d="M0,0 H{size} V{size} H0 Z {hole}" fill="url(#sc)" fill-rule="evenodd"/></g>')
        for i, (name, turn) in enumerate((("top", 0), ("right", 90), ("bottom", 180), ("left", 270))):
            x, y = i * (size + 6), y0 + size + 6
            out.append(f'<g id="shadow-{name}" transform="translate({x},{y}) rotate({turn},{size / 2},{size / 2})">'
                       f'<rect width="{size}" height="{size}" fill="#000000" fill-opacity="0"/>'
                       f'<rect width="{size}" height="{s}" fill="url(#se)"/></g>')
        out.append(f'<rect id="shadow-center" x="0" y="{y0 + 2 * size + 12}" width="{size}" height="{size}" fill="none"/>')
        for i, side in enumerate(("top", "bottom", "left", "right")):
            w, h = (1, s) if side in ("top", "bottom") else (s, 1)
            out.append(f'<rect id="shadow-hint-{side}-margin" x="{size + 10 + i * (s + 4)}" y="{y0 + 2 * size + 12}" '
                       f'width="{w}" height="{h}" fill="none"/>')
        y0 += 3 * size + 20
    height = y0 + margin + 4
    width = max(3 * step, 4 * (k + int(shadow or 0) + 6), 4 * (margin + 4))
    return ('<?xml version="1.0" encoding="UTF-8"?>\n'
            f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="0 0 {width} {height}">'
            f'<defs>{_COLOR_STYLE.format(back=back, ink=ink)}</defs>' + "".join(out) + "</svg>\n")


# - Writing

def write_plasma_style(parts, folder, options=None) -> Path: #vers 1
    """Plasma style folder from App Settings parts (see appsys_theme_read) and PLASMA_DEFAULTS-like options."""
    from apps.utils.depends.appsys_theme_write import write_kde
    o = {**PLASMA_DEFAULTS, **(options or {})}
    folder = Path(folder)
    folder.mkdir(parents=True)
    write_kde(parts, folder / "colors")
    back, ink = parts["window"], parts["window_text"]
    panel = {"Window": None, "Title bar": parts["title"], "Accent": parts["accent"]}.get(o["panel_color"])
    shadow, b, ba = int(o["shadow"]), int(o["border"]), float(o["border_opacity"])
    popup_margin = max(6, int(o["radius"]) // 2 + 4)
    files = {}
    for variant, solid in (("", False), ("translucent/", False), ("solid/", True), ("opaque/", True)):
        panel_alpha = 1 if solid else o["translucent_opacity"] if variant else o["panel_opacity"]
        files[f"{variant}widgets/panel-background.svg"] = frame_svg(
            back, ink, panel_alpha, o["panel_radius"], b, ba, 0 if variant == "opaque/" else shadow, b + 2, panel)
        popup_alpha = 1 if solid else o["popup_opacity"]
        popup_radius = 0 if variant == "opaque/" else o["radius"]
        for name in ("dialogs/background.svg", "widgets/background.svg"):
            files[f"{variant}{name}"] = frame_svg(back, ink, popup_alpha, popup_radius, b, ba,
                                                  0 if variant == "opaque/" else shadow, popup_margin)
        files[f"{variant}widgets/tooltip.svg"] = frame_svg(
            back, ink, 1 if solid else o["tooltip_opacity"], popup_radius, b, ba,
            0 if variant == "opaque/" else max(0, shadow // 2), max(4, popup_margin - 2))
    for name, text in files.items():
        path = folder / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    from apps.utils.depends.appsys_theme_read import is_dark
    intensity = 0.55 if is_dark(back) else 1.6          # dark themes darken what is behind, light ones brighten it
    (folder / "plasmarc").write_text(
        "[ContrastEffect]\n"
        f"enabled={'true' if o['contrast'] else 'false'}\ncontrast=0.2\nintensity={intensity}\nsaturation=1.7\n\n"
        f"[BlurBehindEffect]\nenabled={'true' if o['blur'] else 'false'}\n\n"
        f"[AdaptiveTransparency]\nenabled={'true' if o['adaptive'] else 'false'}\n", encoding="utf-8")
    (folder / "metadata.json").write_text(json.dumps({
        "KPlugin": {"Id": folder.name, "Name": parts["name"], "Category": "", "EnabledByDefault": True,
                    "Description": "Made with App Settings", "Version": "1.0",
                    "Authors": [{"Name": "App Settings"}], "License": "GPL"},
        "X-Plasma-API": "5.0", "X-App-Settings": o}, indent=4), encoding="utf-8")
    return folder


# - Reading

def plasma_folders() -> list: #vers 1
    data = Path(os.environ.get("XDG_DATA_HOME") or Path.home() / ".local/share")
    return [data / "plasma/desktoptheme", Path("/usr/share/plasma/desktoptheme"),
            Path("/usr/local/share/plasma/desktoptheme")]


def find_plasma_styles() -> list: #vers 1
    """[(name, folder)] of the Plasma styles on this computer, yours hiding system ones of the same name."""
    found = {}
    for root in plasma_folders():
        if root.is_dir():
            for folder in sorted(root.iterdir()):
                if folder.is_dir() and ((folder / "metadata.json").is_file() or (folder / "metadata.desktop").is_file()):
                    found.setdefault(folder.name, folder)
    return sorted(found.items(), key=lambda item: item[0].lower())


def _style_file(folder, name) -> Path:
    """A style's picture, .svg or .svgz; Plasma uses the default style's for any a style leaves out."""
    variant, _, base = name.rpartition("/")             # translucent/widgets/x falls back to widgets/x
    variant = variant if variant.split("/")[0] in ("translucent", "solid", "opaque") else ""
    names = [name, name[len(variant.split("/")[0]) + 1:]] if variant else [name]
    for where in [Path(folder)] + [root / "default" for root in plasma_folders()]:
        for each in names:
            for ext in (".svg", ".svgz"):
                if (where / f"{each}{ext}").is_file():
                    return where / f"{each}{ext}"
    return None


def read_plasma_style(folder) -> dict: #vers 1
    """{"name", "parts" (colours, or None when the style follows the colour scheme), "options"}."""
    from PyQt6.QtCore import QRectF
    from PyQt6.QtGui import QImage, QPainter
    from PyQt6.QtSvg import QSvgRenderer
    from apps.utils.depends.appsys_theme_read import read_kde
    folder = Path(folder)
    meta, name = folder / "metadata.json", folder.name
    if meta.is_file():
        info = json.loads(meta.read_text(encoding="utf-8"))
        name = info.get("KPlugin", {}).get("Name") or name
        if isinstance(info.get("X-App-Settings"), dict):  # made here: everything is written down
            options = {**PLASMA_DEFAULTS, **info["X-App-Settings"]}
            parts = read_kde(folder / "colors") if (folder / "colors").is_file() else None
            return {"name": name, "parts": {**parts, "name": name} if parts else None, "options": options}
    options = dict(PLASMA_DEFAULTS)
    rc = (folder / "plasmarc").read_text(encoding="utf-8", errors="replace") if (folder / "plasmarc").is_file() else ""

    def flag(section, default):
        m = re.search(rf"\[{section}\][^\[]*?enabled\s*=\s*(\w+)", rc, re.S)
        return m.group(1).lower() == "true" if m else default
    options.update(blur=flag("BlurBehindEffect", True), contrast=flag("ContrastEffect", False),
                   adaptive=flag("AdaptiveTransparency", False))

    def look(name, default_alpha):
        """(opacity of the centre, corner size, has shadow) of one frame."""
        path = _style_file(folder, name)
        if not path:
            return default_alpha, None, None
        svg = QSvgRenderer(str(path))
        alpha = default_alpha
        if svg.elementExists("center"):
            image = QImage(8, 8, QImage.Format.Format_ARGB32)
            image.fill(0)
            p = QPainter(image)
            svg.render(p, "center", QRectF(0, 0, 8, 8))
            p.end()
            alpha = round(sum(image.pixelColor(x, y).alphaF() for x in range(8) for y in range(8)) / 64, 2)
        corner = svg.boundsOnElement("topleft").width() if svg.elementExists("topleft") else None
        return alpha, corner, svg.elementExists("shadow-topleft")
    panel, panel_corner, panel_shadow = look("widgets/panel-background", PLASMA_DEFAULTS["panel_opacity"])
    see_through, _c, _s = look("translucent/widgets/panel-background", panel * 0.65)
    popup, popup_corner, popup_shadow = look("dialogs/background", PLASMA_DEFAULTS["popup_opacity"])
    tooltip, _c, _s = look("widgets/tooltip", popup)
    options.update({k: round(v, 2) for k, v in (("panel_opacity", panel), ("translucent_opacity", see_through),
                                                  ("popup_opacity", popup), ("tooltip_opacity", tooltip))})
    if popup_corner is not None:
        options["radius"] = int(round(popup_corner))
    if panel_corner is not None:
        options["panel_radius"] = int(round(panel_corner)) if panel_corner > 3 else 0
    if popup_shadow is not None or panel_shadow is not None:
        options["shadow"] = PLASMA_DEFAULTS["shadow"] if (popup_shadow or panel_shadow) else 0
    parts = read_kde(folder / "colors") if (folder / "colors").is_file() else None
    return {"name": name, "parts": {**parts, "name": name} if parts else None, "options": options}


def apply_style(name) -> str: #vers 1
    """Switch Plasma to a style. Returns what happened."""
    tool = shutil.which("plasma-apply-desktoptheme")
    if not tool:
        return "Saved. Pick it in System Settings > Plasma Style."
    result = subprocess.run([tool, name], capture_output=True, text=True)
    if result.returncode:
        return f"Saved, but Plasma did not switch: {(result.stderr or result.stdout).strip()}"
    return "Now in use."
