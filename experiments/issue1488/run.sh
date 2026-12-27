#!/usr/bin/env bash
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
L=${LAZARUS_DIR:-$(ls -d /usr/lib/lazarus/*/ | sort -V | tail -1)}
OUT=${FPC_OUT:-/tmp/pdf1488}
mkdir -p "$OUT"
source experiments/issue1484/compile_zcad.sh
for DIR in printers printers/unix cairocanvas cairocanvas/unix; do
  ARGS+=("-Fu$L/components/$DIR" "-Fi$L/components/$DIR")
done
compile -Mdelphi experiments/issue1488/printjob.lpr
xvfb-run -a "$OUT/printjob" "${TTF:-/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf}" "$OUT"
python3 experiments/issue1488/check.py "$OUT"
