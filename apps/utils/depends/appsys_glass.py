#this belongs in apps/utils/depends/appsys_glass.py - Version: 1
# X-Seti - December18 2026 - IMG Factory 1.6 - App Settings glass effects

"""
Glass effects for see-through windows: textures laid over the window (frosted, smudged, water,
reeded, pebbled, rain, gloss, edge glow), asking KWin to blur behind a window, and KWin's own
blur and noise strength, which apply to the whole of Plasma.
"""

##Methods list -
# blur_status
# _edge_glow
# _frosted
# _gloss
# kwin_blur_settings
# paint_glass
# _pebbled
# _periodic_field
# _rain
# _reeded
# request_blur
# set_kwin_blur
# _smudged
# texture_tile
# _to_pixmap
# _water
# window_class

import configparser
import os
import shutil
import subprocess
from pathlib import Path

import numpy as np

GLASS_TEXTURES = ("None", "Frosted", "Smudged", "Water", "Reeded", "Pebbled", "Rain", "Gloss", "Edge glow")
GLASS_TIPS = {
    "None": "Plain see-through",
    "Frosted": "Fine grain, like frosted glass",
    "Smudged": "Smears and finger marks on the glass",
    "Water": "Light bent through water: bright caustic lines",
    "Reeded": "Fluted glass: soft vertical ribs",
    "Pebbled": "Hammered glass: dimples catching the light",
    "Rain": "Drops and trails on a window",
    "Gloss": "A sheen across the top, like Aero glass",
    "Edge glow": "Light caught in the edges of the pane",
}
TILE = 256                                              # tiled textures repeat every TILE pixels
_tiles = {}


# - Textures (white light and dark shade as RGBA, tiling without seams)

def _periodic_field(seed, waves=6, low=1, high=5) -> np.ndarray: #vers 1
    """Smooth random field that tiles: a sum of whole-number waves."""
    rng = np.random.default_rng(seed)
    y, x = np.mgrid[0:TILE, 0:TILE] * (2 * np.pi / TILE)
    out = np.zeros((TILE, TILE))
    for _i in range(waves):
        fx, fy = rng.integers(low, high + 1, 2) * rng.choice((-1, 1), 2)
        out += np.sin(fx * x + fy * y + rng.uniform(0, 2 * np.pi)) / max(1, abs(fx) + abs(fy)) ** 0.5
    return (out - out.min()) / max(1e-6, np.ptp(out))


def _frosted(strength) -> np.ndarray: #vers 1
    rng = np.random.default_rng(7)
    n = rng.random((TILE, TILE))
    soft = (n + np.roll(n, 1, 0) + np.roll(n, 1, 1) + np.roll(np.roll(n, 1, 0), 1, 1)) / 4   # fine, not pixel sharp
    light = np.clip((soft - 0.5) * 3, 0, 1) * 85 * strength + 18 * strength      # a milky haze under the grain
    shade = np.clip((0.5 - soft) * 3, 0, 1) * 45 * strength
    return light, shade


def _smudged(strength) -> np.ndarray: #vers 1
    rng = np.random.default_rng(11)
    n = rng.random((TILE, TILE))
    smear = np.zeros_like(n)
    for step in range(24):                              # drag the grain along a slant: smears
        smear += np.roll(np.roll(n, step, axis=1), step // 3, axis=0)
    smear /= 24
    blots = _periodic_field(5, waves=5, low=1, high=3)
    light = np.clip((smear - 0.5) * 6, 0, 1) * (blots ** 2) * 150 * strength + np.clip(n - 0.6, 0, 1) * 40 * strength
    shade = np.clip((0.5 - smear) * 6, 0, 1) * (1 - blots) * 60 * strength
    return light, shade


def _water(strength) -> np.ndarray: #vers 1
    """Caustics: where bent light gathers, thin bright lines."""
    a = _periodic_field(21, waves=7, low=1, high=4)
    b = _periodic_field(22, waves=7, low=1, high=4)
    lines = np.abs(np.sin(a * 9.0)) * np.abs(np.sin(b * 9.0 + 1.3))
    lines = (1 - np.clip(lines * 3.2, 0, 1)) ** 3
    light = lines * 190 * strength + a * 25 * strength
    shade = (1 - a) * 45 * strength
    return light, shade


def _reeded(strength) -> np.ndarray: #vers 1
    x = np.arange(TILE)
    rib = np.sin(2 * np.pi * x / 16.0)                 # 16 pixel ribs, 256 divides evenly
    edge = np.abs(np.cos(2 * np.pi * x / 16.0)) ** 8   # thin bright line where ribs meet
    light = np.tile(np.clip(rib, 0, 1) * 70 + edge * 90, (TILE, 1)) * strength
    shade = np.tile(np.clip(-rib, 0, 1) * 80, (TILE, 1)) * strength
    return light, shade


def _pebbled(strength) -> np.ndarray: #vers 1
    """Hammered glass: overlapping round dimples lit from the top left."""
    rng = np.random.default_rng(31)
    y, x = np.mgrid[0:TILE, 0:TILE]
    h = np.zeros((TILE, TILE))
    for _i in range(160):
        cx, cy, r = rng.uniform(0, TILE), rng.uniform(0, TILE), rng.uniform(9, 18)
        dx = (x - cx + TILE / 2) % TILE - TILE / 2       # wraps, so the dimples tile
        dy = (y - cy + TILE / 2) % TILE - TILE / 2
        h = np.maximum(h, np.clip(1 - (dx ** 2 + dy ** 2) / r ** 2, 0, 1))
    gy, gx = np.gradient(h)
    lit = -(gx + gy) * 6
    light = np.clip(lit, 0, 1) * 140 * strength
    shade = np.clip(-lit, 0, 1) * 100 * strength
    return light, shade


def _rain(strength) -> np.ndarray: #vers 1
    rng = np.random.default_rng(41)
    y, x = np.mgrid[0:TILE, 0:TILE]
    light, shade = np.zeros((TILE, TILE)), np.zeros((TILE, TILE))
    for _i in range(45):
        cx, cy, r = rng.uniform(0, TILE), rng.uniform(0, TILE), rng.uniform(3, 10)
        dx = (x - cx + TILE / 2) % TILE - TILE / 2       # wraps, so drops tile
        dy = (y - cy + TILE / 2) % TILE - TILE / 2
        d = np.sqrt(dx ** 2 + (dy * 0.85) ** 2) / r
        inside = d < 1
        light += inside * np.clip(1 - np.hypot(dx + r * 0.35, dy + r * 0.35) / (r * 0.45), 0, 1) * 230
        shade += inside * np.clip(d - 0.55, 0, 1) * 160
        if rng.random() < 0.4:                           # a trail above some drops
            trail = (np.abs(dx) < r * 0.25) & (dy < 0) & (dy > -r * 6)
            light += trail * 45
    return np.clip(light, 0, 255) * strength, np.clip(shade, 0, 255) * strength


def _to_pixmap(light, shade): #vers 1
    """Light (white) over shade (black) as one premultiplied QPixmap."""
    from PyQt6.QtGui import QImage, QPixmap
    la, sa = np.clip(light, 0, 255) / 255, np.clip(shade, 0, 255) / 255
    alpha = la + sa * (1 - la)
    white = la                                          # premultiplied white part
    rgba = np.zeros((light.shape[0], light.shape[1], 4), np.uint8)
    rgba[..., 0] = rgba[..., 1] = rgba[..., 2] = np.round(white * 255)
    rgba[..., 3] = np.round(alpha * 255)
    image = QImage(rgba.data, rgba.shape[1], rgba.shape[0], rgba.shape[1] * 4,
                   QImage.Format.Format_RGBA8888_Premultiplied)
    return QPixmap.fromImage(image.copy())


def texture_tile(name, strength): #vers 1
    """Tiled texture as a QPixmap; None for textures drawn per window (Gloss, Edge glow) or None."""
    makers = {"Frosted": _frosted, "Smudged": _smudged, "Water": _water, "Reeded": _reeded,
              "Pebbled": _pebbled, "Rain": _rain}
    if name not in makers:
        return None
    key = (name, round(strength, 2))
    if key not in _tiles:
        _tiles[key] = _to_pixmap(*makers[name](strength))
    return _tiles[key]


def _gloss(p, rect, strength): #vers 1
    """Aero sheen: a soft diagonal band of light over the top of the window."""
    from PyQt6.QtCore import QPointF
    from PyQt6.QtGui import QColor, QLinearGradient
    g = QLinearGradient(QPointF(rect.left(), rect.top()), QPointF(rect.left() + rect.width() * 0.35,
                                                                  rect.top() + rect.height() * 0.6))
    g.setColorAt(0, QColor(255, 255, 255, round(110 * strength)))
    g.setColorAt(0.45, QColor(255, 255, 255, round(45 * strength)))
    g.setColorAt(0.46, QColor(255, 255, 255, round(12 * strength)))
    g.setColorAt(1, QColor(255, 255, 255, 0))
    p.fillRect(rect, g)


def _edge_glow(p, rect, strength): #vers 1
    """Light in the edges of the pane, fading inward."""
    from PyQt6.QtCore import QPointF, QRectF
    from PyQt6.QtGui import QColor, QLinearGradient
    size = 14
    for a, b, area in ((QPointF(rect.left(), 0), QPointF(rect.left() + size, 0),
                        QRectF(rect.left(), rect.top(), size, rect.height())),
                       (QPointF(rect.right(), 0), QPointF(rect.right() - size, 0),
                        QRectF(rect.right() - size, rect.top(), size, rect.height())),
                       (QPointF(0, rect.top()), QPointF(0, rect.top() + size),
                        QRectF(rect.left(), rect.top(), rect.width(), size)),
                       (QPointF(0, rect.bottom()), QPointF(0, rect.bottom() - size),
                        QRectF(rect.left(), rect.bottom() - size, rect.width(), size))):
        g = QLinearGradient(a, b)
        g.setColorAt(0, QColor(255, 255, 255, round(120 * strength)))
        g.setColorAt(1, QColor(255, 255, 255, 0))
        p.fillRect(area, g)


def paint_glass(p, rect, name, strength): #vers 1
    """Lay the glass texture over rect (already holding the window's tint). strength 0-1."""
    if name in (None, "None") or strength <= 0:
        return
    if name == "Gloss":
        _gloss(p, rect, strength)
    elif name == "Edge glow":
        _edge_glow(p, rect, strength)
    else:
        tile = texture_tile(name, strength)
        if tile is not None:
            p.drawTiledPixmap(rect, tile)


# - Blur behind a window

def window_class() -> str: #vers 1
    """Name KWin knows this program's windows by, for force-blur effects."""
    from PyQt6.QtGui import QGuiApplication
    return QGuiApplication.desktopFileName() or Path(QGuiApplication.applicationFilePath() or "python3").name


def blur_status() -> str: #vers 1
    """Whether this program can ask KWin to blur behind its windows."""
    from PyQt6.QtGui import QGuiApplication
    if QGuiApplication.platformName() == "xcb":
        return "KWin blurs behind see-through windows (X11)."
    if QGuiApplication.platformName().startswith("wayland"):
        return (f"On Wayland a Python program can't ask KWin for blur. Install the Glass or Better Blur DX "
                f"KWin effect and add the window class '{window_class()}' to its force blur list "
                f"(it also gives water-like refraction).")
    return "Blur behind needs KWin."


def request_blur(window, on) -> bool: #vers 1
    """Ask KWin to blur behind the whole of window (X11 / XWayland). True when asked."""
    from PyQt6.QtGui import QGuiApplication
    if QGuiApplication.platformName() != "xcb" or not window.isWindow():
        return False
    import ctypes
    import ctypes.util
    x11 = ctypes.cdll.LoadLibrary(ctypes.util.find_library("X11") or "libX11.so.6")
    x11.XOpenDisplay.restype = ctypes.c_void_p
    x11.XOpenDisplay.argtypes = [ctypes.c_char_p]
    x11.XInternAtom.restype = ctypes.c_ulong
    x11.XInternAtom.argtypes = [ctypes.c_void_p, ctypes.c_char_p, ctypes.c_int]
    x11.XChangeProperty.argtypes = [ctypes.c_void_p, ctypes.c_ulong, ctypes.c_ulong, ctypes.c_ulong,
                                    ctypes.c_int, ctypes.c_int, ctypes.c_void_p, ctypes.c_int]
    x11.XDeleteProperty.argtypes = [ctypes.c_void_p, ctypes.c_ulong, ctypes.c_ulong]
    x11.XFlush.argtypes = x11.XCloseDisplay.argtypes = [ctypes.c_void_p]
    display = x11.XOpenDisplay(None)
    if not display:
        return False
    atom = x11.XInternAtom(display, b"_KDE_NET_WM_BLUR_BEHIND_REGION", 0)
    wid = int(window.winId())
    if on:                                              # no region given: the whole window
        cardinal = x11.XInternAtom(display, b"CARDINAL", 0)
        x11.XChangeProperty(display, wid, atom, cardinal, 32, 0, None, 0)
    else:
        x11.XDeleteProperty(display, wid, atom)
    x11.XFlush(display)
    x11.XCloseDisplay(display)
    return True


# - KWin's blur effect (all of Plasma)

def kwin_blur_settings() -> dict: #vers 1
    """{"enabled", "strength" 1-15, "noise" 0-14} from kwinrc, KWin's defaults where unset."""
    rc = configparser.ConfigParser(strict=False, interpolation=None)
    rc.optionxform = str
    config = Path(os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config") / "kwinrc"
    rc.read(config, encoding="utf-8")

    def get(section, key, default):
        try:
            return rc.get(section, key, fallback=default)
        except configparser.Error:
            return default
    return {"enabled": str(get("Plugins", "blurEnabled", "true")).lower() == "true",
            "strength": int(get("Effect-blur", "BlurStrength", 10)),
            "noise": int(get("Effect-blur", "NoiseStrength", 5))}


def set_kwin_blur(enabled, strength, noise) -> str: #vers 1
    """Write KWin's blur settings and reload the effect. Returns what happened."""
    tool = shutil.which("kwriteconfig6") or shutil.which("kwriteconfig5")
    if not tool:
        return "KWin's settings tool (kwriteconfig6) is not installed."
    for group, key, value in (("Plugins", "blurEnabled", "true" if enabled else "false"),
                              ("Effect-blur", "BlurStrength", str(int(strength))),
                              ("Effect-blur", "NoiseStrength", str(int(noise)))):
        subprocess.run([tool, "--file", "kwinrc", "--group", group, "--key", key, value], check=True)
    if not shutil.which("dbus-send"):
        return "Saved. Log out and back in to see it."
    method = "reconfigureEffect" if enabled else "unloadEffect"
    calls = [["loadEffect"], [method]] if enabled else [[method]]
    for (name,) in calls:
        result = subprocess.run(["dbus-send", "--session", "--type=method_call", "--dest=org.kde.KWin", "/Effects",
                                 f"org.kde.kwin.Effects.{name}", "string:blur"], capture_output=True, text=True)
        if result.returncode:
            return "Saved. KWin is not running, so it applies next time you use Plasma."
    return "KWin blur updated."
