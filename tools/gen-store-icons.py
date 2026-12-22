#!/usr/bin/env python3
"""Generate Microsoft Store / MSIX logo assets for Learning A Book.

Usage:
    python tools/gen-store-icons.py

Creates:
    packaging/Assets/*.png      - MSIX tile/splash logos referenced by AppxManifest.xml
    packaging/Assets/StoreListingLogo.png - 300x300 logo for the Partner Center listing
    assets/icons/app.png        - 256x256 app icon used for the SDL window/taskbar icon
    assets/icons/app.ico        - multi-resolution Windows icon

Requires Pillow (and numpy, optional).
"""

import os
import struct
from PIL import Image, ImageDraw, ImageFont

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FONT_PATH = os.path.join(ROOT, "assets", "fonts", "LXGWWenKai-Regular.ttf")
ASSETS_DIR = os.path.join(ROOT, "packaging", "Assets")
ICONS_DIR = os.path.join(ROOT, "assets", "icons")

# Brand palette
TOP = (24, 34, 72)      # deep navy
BOTTOM = (18, 110, 130)  # teal
ACCENT = (255, 214, 102)  # warm amber

TITLE_CN = "书"
TITLE_EN = "Learning A Book"


def gradient(width, height):
    """Diagonal navy -> teal gradient (RGB)."""
    import numpy as np
    ys, xs = np.mgrid[0:height, 0:width]
    tx = xs / max(1, width - 1) * 0.35
    ty = ys / max(1, height - 1) * 0.65
    t = np.clip(tx + ty, 0.0, 1.0)
    r = (TOP[0] + (BOTTOM[0] - TOP[0]) * t).astype(np.uint8)
    g = (TOP[1] + (BOTTOM[1] - TOP[1]) * t).astype(np.uint8)
    b = (TOP[2] + (BOTTOM[2] - TOP[2]) * t).astype(np.uint8)
    return Image.fromarray(np.dstack([r, g, b]), "RGB")


def rounded_mask(width, height, radius):
    mask = Image.new("L", (width * 4, height * 4), 0)
    d = ImageDraw.Draw(mask)
    r = int(radius * 4)
    d.rounded_rectangle((0, 0, width * 4 - 1, height * 4 - 1), radius=r, fill=255)
    return mask.resize((width, height), Image.LANCZOS)


def font(size):
    return ImageFont.truetype(FONT_PATH, size)


def draw_centered(draw, box, text, fill, font_obj, stroke_width=0):
    x0, y0, x1, y1 = box
    bbox = draw.textbbox((0, 0), text, font=font_obj, stroke_width=stroke_width)
    tw, th = bbox[2] - bbox[0], bbox[3] - bbox[1]
    x = x0 + (x1 - x0 - tw) / 2 - bbox[0]
    y = y0 + (y1 - y0 - th) / 2 - bbox[1]
    draw.text((x, y), text, font=font_obj, fill=fill, stroke_width=stroke_width)


def square_icon(size, rounded=True):
    """Full-bleed square icon with glyph."""
    ss = 2  # supersample
    W = size * ss
    bg = gradient(W, W).convert("RGBA")
    if rounded:
        mask = rounded_mask(W, W, W * 0.2)
        img = Image.new("RGBA", (W, W), (0, 0, 0, 0))
        img.paste(bg, (0, 0), mask)
    else:
        img = bg
    draw = ImageDraw.Draw(img)
    # book glyph "书"
    f = font(int(W * 0.56))
    draw_centered(draw, (0, -int(W * 0.02), W, W), TITLE_CN, (255, 255, 255, 255), f)
    # amber underline
    bar_h = max(2, int(W * 0.035))
    bar_w = int(W * 0.34)
    x0 = (W - bar_w) // 2
    y0 = int(W * 0.80)
    draw.rounded_rectangle((x0, y0, x0 + bar_w, y0 + bar_h),
                           radius=bar_h // 2, fill=ACCENT + (255,))
    return img.resize((size, size), Image.LANCZOS)


def wide_tile(width, height):
    ss = 2
    W, H = width * ss, height * ss
    bg = gradient(W, H).convert("RGBA")
    mask = rounded_mask(W, H, H * 0.16)
    img = Image.new("RGBA", (W, H), (0, 0, 0, 0))
    img.paste(bg, (0, 0), mask)
    draw = ImageDraw.Draw(img)
    f = font(int(H * 0.56))
    # glyph on the left
    gbox = (int(W * 0.04), 0, int(W * 0.36), H)
    draw_centered(draw, gbox, TITLE_CN, (255, 255, 255, 255), f)
    # amber bar between glyph and text
    bx = int(W * 0.375)
    draw.rounded_rectangle((bx, int(H * 0.22), bx + max(2, int(W * 0.008)),
                            int(H * 0.78)), radius=2, fill=ACCENT + (255,))
    # two lines: "Learning" / "A Book"
    f2 = font(int(H * 0.19))
    tx0 = int(W * 0.43)
    draw.text((tx0, int(H * 0.30)), "Learning", font=f2, fill=(255, 255, 255, 255))
    draw.text((tx0, int(H * 0.54)), "A Book", font=font(int(H * 0.24)),
              fill=ACCENT + (255,))
    return img.resize((width, height), Image.LANCZOS)


def splash_screen(width, height):
    ss = 2
    W, H = width * ss, height * ss
    img = gradient(W, H).convert("RGBA")
    draw = ImageDraw.Draw(img)
    # icon on the left of the title
    glyph_size = int(H * 0.42)
    f = font(glyph_size)
    gbox = (int(W * 0.16), 0, int(W * 0.16) + glyph_size, H)
    draw_centered(draw, gbox, TITLE_CN, (255, 255, 255, 255), f)
    tx = int(W * 0.16) + glyph_size + int(W * 0.035)
    draw.text((tx, int(H * 0.36)), "Learning A Book",
              font=font(int(H * 0.14)), fill=(255, 255, 255, 255))
    draw.text((tx, int(H * 0.55)), "E-book reader · highlights · notes",
              font=font(int(H * 0.065)), fill=(210, 230, 240, 255))
    return img.resize((width, height), Image.LANCZOS)



def super_hero(width=1920, height=1080):
    """16:9 Store hero art (超级英雄图) for the Store listing."""
    img = gradient(width, height).convert("RGBA")
    draw = ImageDraw.Draw(img)
    # left-side glyph with amber underline
    glyph_h = int(height * 0.58)
    glyph_size = glyph_h
    gx0 = int(width * 0.10)
    gbox = (gx0, int(height * 0.14), gx0 + glyph_size, int(height * 0.14) + glyph_size)
    draw_centered(draw, gbox, TITLE_CN, (255, 255, 255, 255), font(glyph_size))
    bar_w = int(glyph_size * 0.62)
    bar_h = max(6, int(height * 0.014))
    bx = gx0 + (glyph_size - bar_w) // 2
    by = int(height * 0.14) + glyph_size + int(height * 0.03)
    draw.rounded_rectangle((bx, by, bx + bar_w, by + bar_h),
                           radius=bar_h // 2, fill=ACCENT + (255,))
    # title and tagline on the right
    tx = gx0 + glyph_size + int(width * 0.045)
    draw.text((tx, int(height * 0.30)), "Learning A Book",
              font=font(int(height * 0.105)), fill=(255, 255, 255, 255))
    draw.text((tx, int(height * 0.48)), "Read. Highlight. Take notes.",
              font=font(int(height * 0.055)), fill=ACCENT + (255,))
    draw.text((tx, int(height * 0.60)), "A lightweight e-book reader for Windows",
              font=font(int(height * 0.04)), fill=(210, 230, 240, 255))
    return img


def super_hero_zh(width=1920, height=1080):
    """16:9 Store hero art (超级英雄图) for the Chinese Store listing."""
    img = gradient(width, height).convert("RGBA")
    draw = ImageDraw.Draw(img)
    glyph_size = int(height * 0.58)
    gx0 = int(width * 0.10)
    gbox = (gx0, int(height * 0.14), gx0 + glyph_size, int(height * 0.14) + glyph_size)
    draw_centered(draw, gbox, TITLE_CN, (255, 255, 255, 255), font(glyph_size))
    bar_w = int(glyph_size * 0.62)
    bar_h = max(6, int(height * 0.014))
    bx = gx0 + (glyph_size - bar_w) // 2
    by = int(height * 0.14) + glyph_size + int(height * 0.03)
    draw.rounded_rectangle((bx, by, bx + bar_w, by + bar_h),
                           radius=bar_h // 2, fill=ACCENT + (255,))
    tx = gx0 + glyph_size + int(width * 0.045)
    draw.text((tx, int(height * 0.30)), "Learning A Book",
              font=font(int(height * 0.105)), fill=(255, 255, 255, 255))
    draw.text((tx, int(height * 0.485)), "阅读 · 高亮 · 记录笔记",
              font=font(int(height * 0.058)), fill=ACCENT + (255,))
    draw.text((tx, int(height * 0.60)), "轻量多格式电子书阅读器",
              font=font(int(height * 0.042)), fill=(210, 230, 240, 255))
    return img

def transparent_glyph(size, fill):
    W = size * 4
    img = Image.new("RGBA", (W, W), (0, 0, 0, 0))
    draw = ImageDraw.Draw(img)
    f = font(int(W * 0.80))
    draw_centered(draw, (0, 0, W, W), TITLE_CN, fill, f)
    return img.resize((size, size), Image.LANCZOS)


def save(img, name, scale_dir=ASSETS_DIR):
    os.makedirs(scale_dir, exist_ok=True)
    path = os.path.join(scale_dir, name)
    img.save(path, "PNG")
    return path


def main():
    os.makedirs(ASSETS_DIR, exist_ok=True)
    os.makedirs(ICONS_DIR, exist_ok=True)

    # Base square / wide / splash assets with scale variants
    tiles = {
        # name: (generator, base w, base h)
        "StoreLogo": (lambda w, h: square_icon(w), 50, 50),
        "Square44x44Logo": (lambda w, h: square_icon(w), 44, 44),
        "Square71x71Logo": (lambda w, h: square_icon(w), 71, 71),
        "Square150x150Logo": (lambda w, h: square_icon(w), 150, 150),
        "Square310x310Logo": (lambda w, h: square_icon(w), 310, 310),
        "Wide310x150Logo": (lambda w, h: wide_tile(w, h), 310, 150),
        "SplashScreen": (lambda w, h: splash_screen(w, h), 620, 300),
    }
    scales = {"": 1.0, ".scale-100": 1.0, ".scale-125": 1.25,
              ".scale-150": 1.5, ".scale-200": 2.0}
    cache = {}
    for name, (gen, bw, bh) in tiles.items():
        for suffix, factor in scales.items():
            w, h = int(round(bw * factor)), int(round(bh * factor))
            key = (name, w, h)
            if key not in cache:
                cache[key] = gen(w, h)
            save(cache[key], f"{name}{suffix}.png")

    # Square44x44Logo targetsize variants (taskbar / start menu)
    for ts in (16, 24, 32, 48, 256):
        for alt, fill in (("altform-unplated", (255, 255, 255, 255)),
                          ("altform-lightunplated", (24, 34, 72, 255))):
            img = transparent_glyph(ts, fill)
            save(img, f"Square44x44Logo.targetsize-{ts}_{alt}.png")

    # Store listing logo (300x300) required by Partner Center
    save(square_icon(300), "StoreListingLogo.png")

    # 16:9 Store hero art (1920x1080), English and Chinese listings
    save(super_hero(1920, 1080), "SuperHeroArt_1920x1080.png")
    save(super_hero(1920, 1080), "SuperHeroArt_1920x1080_en.png")
    save(super_hero_zh(1920, 1080), "SuperHeroArt_1920x1080_zh.png")

    # App icon for the window / taskbar and exe resources
    app_icon = square_icon(256, rounded=True)
    save(app_icon, "app.png", ICONS_DIR)
    # ICO with multiple resolutions
    ico_sizes = [16, 24, 32, 48, 64, 128, 256]
    app_icon.save(os.path.join(ICONS_DIR, "app.ico"), format="ICO",
                  sizes=[(s, s) for s in ico_sizes])

    print("Generated Store icons in", ASSETS_DIR)
    print("Generated app icons in", ICONS_DIR)


if __name__ == "__main__":
    main()
