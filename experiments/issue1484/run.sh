#!/bin/bash
set -eu
out=${1:-/tmp/pdf1484}
mkdir -p "$out"
fpc -Fucad_source/zcad/velec/PDFEXPORT -FU"$out" -FE"$out" experiments/issue1484/test_pdf.pas
pdf="$out/test.pdf"
"$out/test_pdf" /usr/share/fonts/truetype/dejavu/DejaVu{Sans,Serif}.ttf "$pdf"
pdfinfo "$pdf" | grep -E '^Pages: +1$'
pdffonts "$pdf" > "$out/fonts.txt"
cat "$out/fonts.txt"
awk 'NR>2 && /yes +no +yes/ {n++} END {exit !(NR==4 && n==2)}' "$out/fonts.txt"
pdftotext -raw "$pdf" "$out/text.txt"
grep -F 'Привет Ёё Йй № 125' "$out/text.txt"
grep -F 'Съёмка и подъём' "$out/text.txt"
grep -F 'Поворот' "$out/text.txt"
test "$(grep -Fc 'Проверка TTF: Привет, мир! Ёжик, подъём, съёмка, йод, № 125.' "$out/text.txt")" = 2
