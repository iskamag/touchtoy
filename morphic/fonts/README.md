# Proportional type

`AdwaitaSans-Regular.ttf` is the unmodified Adwaita Sans font distributed by
Adwaita Fonts (copied from the host's `/usr/share/fonts/Adwaita/`). Its SIL Open
Font License and copyright notices are included in [LICENSE](LICENSE).

`sans.raw` is a 1024 × 2048 single-channel coverage atlas rasterized at 64 pixels.
`sans.sexp` contains glyph bounds, advances and pair kerning. All text morphs share
one 2 MiB texture. Text edits update geometry; rendering does not rasterize fonts.
Pillow and a system font installation are not required at runtime.

The atlas includes printable Latin through U+017F, Cyrillic U+0400–U+04FF,
common punctuation and the tool guide symbols. Unsupported characters use the
replacement glyph. This is a bounded glyph renderer, without full text shaping
or automatic font fallback.

To regenerate both assets from the bundled font, install Pillow and run:

```sh
python3 scripts/build-font.py
```
