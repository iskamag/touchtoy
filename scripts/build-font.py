#!/usr/bin/env python3
"""Rebuild the shared font atlas and metrics. Requires Pillow only at build time."""
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

root = Path(__file__).resolve().parent.parent / 'morphic' / 'fonts'
font = ImageFont.truetype(str(root / 'AdwaitaSans-Regular.ttf'), 64)
codes = sorted(set(range(32, 384)) | set(range(0x400, 0x500)) |
               {0x2013, 0x2014, 0x2018, 0x2019, 0x201c, 0x201d, 0x2026,
                0x2190, 0x2191, 0x2192, 0x2193, 0x25cb, 0x2715, 0xfffd})
atlas = Image.new('L', (1024, 4096))
draw = ImageDraw.Draw(atlas)
x = y = 2
row_height = 0
metrics = []
for code in codes:
    char = chr(code)
    if not char.isprintable():
        continue
    left, top, right, bottom = font.getbbox(char, anchor='ls')
    width, height = right-left, bottom-top
    if x+width+2 > atlas.width:
        x = 2
        y += row_height+4
        row_height = 0
    draw.text((x-left, y-top), char, font=font, fill=255, anchor='ls')
    metrics.append((code, x, y, width, height, left, top, font.getlength(char)))
    x += width+4
    row_height = max(row_height, height)
height = 1 << (y+row_height+3).bit_length()
atlas = atlas.crop((0, 0, 1024, height))
(root / 'sans.raw').write_bytes(atlas.tobytes())
# Kerning is measured once here, never by rasterising strings in the render loop.
letters = ''.join(chr(i) for i in range(32, 127)) + ''.join(chr(i) for i in range(0x410, 0x450))
kern = []
advances = {chr(row[0]): row[-1] for row in metrics}
for a in letters:
    for b in letters:
        amount = font.getlength(a+b)-advances[a]-advances[b]
        if abs(amount) > .01:
            kern.append((ord(a), ord(b), amount))
with (root / 'sans.sexp').open('w') as out:
    ascent, descent = font.getmetrics()
    out.write(f'(:size 64 :width 1024 :height {height} :ascent {ascent} :descent {descent}\n :glyphs (\n')
    for row in metrics:
        out.write('  ('+' '.join(map(str, row))+')\n')
    out.write(') :kerning (\n')
    for row in kern:
        out.write('  ('+' '.join(map(str, row))+')\n')
    out.write('))\n')
print(f'{len(metrics)} glyphs; shared {atlas.width}x{atlas.height} atlas; {len(kern)} kerning pairs')
