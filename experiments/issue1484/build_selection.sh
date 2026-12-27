#!/usr/bin/env bash
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
L=${LAZARUS_DIR:-$(ls -d /usr/lib/lazarus/*/ | sort -V | tail -1)}
OUT=${FPC_OUT:-/tmp/pdf1484/zcad}
mkdir -p "$OUT"
source experiments/issue1484/compile_zcad.sh
compile -Mdelphi experiments/issue1484/selection.lpr
xvfb-run -a "$OUT/selection" /usr/share/fonts/truetype/dejavu/DejaVu{Sans,Serif}.ttf "$OUT/selection.pdf"
pdftotext -raw "$OUT/selection.pdf" "$OUT/selection.txt"
grep -F 'Надпись Ёё Йй № 0' "$OUT/selection.txt"
grep -F 'Надпись Ёё Йй № 1' "$OUT/selection.txt"
