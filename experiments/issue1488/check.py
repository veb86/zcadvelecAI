"""Проверка реальных файлов двух устройств и растрового предпросмотра."""
import re
import sys
from pathlib import Path

import pymupdf

out = Path(sys.argv[1])
mm = 72 / 25.4
label = "Привет Ёё Йй № 125"


def check_pdf(name, width, height, scale):
    with pymupdf.open(out / name) as doc:
        assert len(doc) == 1
        page = doc[0]
        assert abs(page.rect.width - width * mm) <= 0.5
        assert abs(page.rect.height - height * mm) <= 0.5
        assert not page.get_images()
        assert b"W n" in page.read_contents()
        (line,) = page.get_drawings()
        assert line["type"] == "s"
        assert abs(line["rect"].width / mm - 100 * scale) < 0.01
        left = (width - 150 * scale) / 2 + 10 * scale
        assert abs(line["rect"].x0 / mm - left) < 0.01
        (font,) = page.get_fonts()
        assert doc.extract_font(font[0])[3]
        assert doc.xref_get_key(font[0], "ToUnicode")[0] == "xref"
        assert page.get_text().strip() == label
        (hit,) = page.search_for("Привет")
        assert abs(hit.x0 / mm - left) < 0.01


check_pdf("portrait.pdf", 210, 297, 1)
check_pdf("landscape.pdf", 420, 297, 2.8)

preview = pymupdf.Pixmap(str(out / "preview.bmp"))
assert abs(preview.width * 297 / 420 - preview.height) < 1
row = round(preview.height / 2 + 30 * preview.width / 150)
assert any(
    abs(sum(preview.pixel(x, y)[0] < 128 for x in range(preview.width - 1))
        - preview.width * 100 / 150) <= 2
    for y in range(row - 1, row + 2)
)

ps = (out / "printer.ps").read_text(encoding="latin1")
assert "showpage" in ps and "%%EOF" in ps
segment = re.search(r"%DoMoveTo\((\d+),(\d+)\)\s+.*moveto\s+%DoLineTo\((\d+),\2\)", ps)
assert segment and abs(int(segment[3]) - int(segment[1]) - 1000) <= 1
print("Print OK — A4 1:1, A3 fit, TTF, Unicode, preview, PostScript")
