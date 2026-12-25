# `ie-portrait` — Infinity Engine Portrait Converter

A small, self-contained CLI tool for converting high-resolution master portraits (PNG/JPG/WebP) into binary-verified, drop-in `.BMP` portraits for **Baldur's Gate 1 + TotSC**, **Baldur's Gate II: Shadows of Amn + Throne of Bhaal**, **Baldur's Gate Trilogy (BGT)**, and **Enhanced Editions (BG:EE / BG2:EE / EET)**.

## Requirements

- Python 3.8+
- [Pillow](https://pillow.readthedocs.io/) (`pip install pillow`)

## Installation into `~/dotfiles/bin`

```bash
cp ie-portrait ~/dotfiles/bin/ie-portrait
chmod +x ~/dotfiles/bin/ie-portrait
```

## Usage

```bash
# Convert a single portrait for Classic BG1 / BG2 / BGT (default)
ie-portrait my_sorcerer.png -n KORH30 -o /path/to/game/Portraits

# Batch-convert an entire folder of master PNGs
ie-portrait ./masters/ -o /path/to/game/Portraits

# Generate both Classic (L=110x170, S=38x60 8-bit) and Extended (L=210x330, M=110x170, S=38x60 24-bit)
ie-portrait ./masters/ -f both -o ./ie_portraits --contact-sheet ./preview.png

# Extended 3-size set only (BG2 Portrait.bif / ToB epilogues / BG:EE / EET)
ie-portrait ./masters/ -f extended -o ./ee_portraits
```

### Options

| Flag | Default | Purpose |
| --- | --- | --- |
| `-o`, `--out` | `./portraits_out` | Output directory |
| `-n`, `--name` | Derived from filename | Explicit 1–7 char ASCII base ResRef name (single-file mode) |
| `-f`, `--format` | `classic` | `classic`, `extended`, or `both` |
| `--top-bias` | `0.25` | Vertical crop bias (`0.0` = top, `0.5` = center) if source is taller than `~7:11` |
| `--no-sharpen` | off | Skip subtle unsharp mask on `38×60` sidebar icons |
| `--contact-sheet` | — | Optional PNG showing actual `110×170` + `38×60` in-game scale |

Every generated `.bmp` is automatically verified after writing for a 40-byte `BITMAPINFOHEADER`, uncompressed `BI_RGB` (`compression = 0`), exact pixel dimensions, exact bit depth, and strict 8.3 ResRef filename compliance.

---

## Canonical Infinity Engine Portrait Specifications

Verified directly against original BG1+TotSC (`Readme.txt`, `Data/Gui.bif`) and BG2:SoA+ToB (`readme.txt`, `data/Portrait.bif`, `data/25Portrt.bif`):

- **Container**: Uncompressed Windows Bitmap (`.BMP`), 40-byte `BITMAPINFOHEADER`, `BI_RGB` (`0`), bottom-up scanlines.
- **Filename / ResRef limit**: `1–7` uppercase ASCII characters + `1`-letter size suffix (`S`, `M`, `L`) = **8 characters max** before `.bmp`.
- **Aspect ratio**: `~7:11` (`0.633–0.647`). Master art generated at **2:3** (`0.667`) requires less than 4% horizontal trim with zero distortion.

| Target | Small (`*S.bmp`) | Medium (`*M.bmp`) | Large (`*L.bmp`) | Notes |
| --- | --- | --- | --- | --- |
| **Classic BG1 + TotSC (`Portraits/`)** | `38 × 60`, **8-bit indexed** (256 colors) | — | `110 × 170`, **24-bit RGB** | BG1 strictly requires 8-bit color for `*S.bmp`. |
| **Classic BG2: SoA + ToB & BGT (`portraits/`)** | `38 × 60`, **8-bit indexed** (or 24-bit) | — | `110 × 170`, **24-bit RGB** | Official BG2 `readme.txt` recommends 8-bit `S` ("runs faster") and `110×170` 24-bit `L` for custom PC selection — making `classic` universally compatible across BG1, BG2, and BGT. |
| **BG2 BIFs / ToB Epilogue / BG:EE / EET** | `38 × 60`, **24-bit RGB** | `110 × 170`, **24-bit RGB** | `210 × 330`, **24-bit RGB** | Matches `bg2/data/Portrait.bif` and `25Portrt.bif` (`SAREVOKL` `210×330`, `SAREVOKM` `110×170`). |

> **Why the `L` vs `M` difference exists:** Classic BG1 & BG2 custom portrait dialogs ask for `L` (`110×170`) and `S` (`38×60`), whereas BG2's internal `Portrait.bif`, ToB epilogues, and the Enhanced Editions shift `110×170` to `M` and use `210×330` for `L`. Keeping master PNGs around lets `ie-portrait` emit either layout on demand.

---

## Art Direction Notes: Classic Baldur's Gate Chiaroscuro Style

Original Baldur's Gate 1 & 2 portraits (notably Mike Sass's work) share specific compositional traits that help custom portraits blend seamlessly with BioWare's UI and stay legible at `38×60`:

1. **Tight head-and-shoulders bust framing**: Place the head and face prominently in the upper two-thirds of a `2:3` vertical frame. Waist-up or wide compositions turn the face into an unreadable smudge at `38×60`.
2. **Painterly digital oil texture**: Visible brushwork, grounded medieval fabrics/leather/metal, and natural skin texture read far better in the Infinity Engine's stone UI frames than glossy 3D CGI or flat cel-shaded anime.
3. **Warm/cool chiaroscuro lighting**: Strong directional warm key light (candlelight, hearth, or forge glow) paired with deep umber or twilight shadows carves clear facial planes that survive 256-color median-cut quantization (`38×60` 8-bit) without looking muddy.
4. **Full-bleed, no borders or text**: The engine draws its own portrait frame; avoid painted borders, vignettes that clip the edges unevenly, or text overlays.
5. **Tip for generating varied sets**: Passing an existing portrait as an image reference locks in costume, lighting, and brushwork tightly (great for aging the *same* character across BG1 → SoA → ToB), while pure text prompting with the same art-direction recipe produces stronger variety in poses, hairstyles, and faces.
