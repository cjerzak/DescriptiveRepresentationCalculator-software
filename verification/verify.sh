#!/usr/bin/env bash
# End-to-end 5-gate verification runner for DescRepVerify
# (strictly scoped to DescriptiveRepresentationCalculator-software):
#   1. Live R + Python exact-rational differential bridge against DescriptiveRepresentationCalculator/R/*.R
#   2. Lean 4.37.0-rc2 compilation of all DescRepVerify modules (-DautoImplicit=false -DwarningAsError=true)
#   3. Environment-wide axiom & unsafe-declaration audit (Audit.lean)
#   4. Standalone kernel replay via leanchecker (--verbose, plus optional --fresh)
#   5. Prohibited proof-shortcut & module-completeness gate (sorry, admit, axiom, unsafe, native_decide, sorryAx)
set -euo pipefail
cd "$(dirname "$0")"

export PATH="$HOME/.elan/bin:$PATH"
export LEAN_NUM_THREADS="${LEAN_NUM_THREADS:-2}"
export OMP_NUM_THREADS=1 MKL_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1
export PYTHONDONTWRITEBYTECODE=1
export JAX_PLATFORMS=cpu
unset LEAN_PATH

case "${1:-}" in
  ""|--fresh) ;;
  *) echo "Usage: ./verify.sh [--fresh]" >&2; exit 2 ;;
esac
if [[ $# -gt 1 ]]; then
  echo "Usage: ./verify.sh [--fresh]" >&2
  exit 2
fi

if [[ -n "${PYTHON:-}" ]]; then
  py="$PYTHON"
elif [[ -x "$PWD/../.venv/bin/python" ]]; then
  py="$PWD/../.venv/bin/python"
elif [[ -x "/Users/cjerzak/miniconda3/bin/python3" ]]; then
  py="/Users/cjerzak/miniconda3/bin/python3"
else
  py="python3"
fi

echo "==> [1/5] Running live R + Python exact-rational differential bridge checks..."
"$py" -B bridge/verify_bridges.py

echo "==> [2/5] Building DescRepVerify with Lean $(lake env lean --version | head -n 1)..."
lake build DescRepVerify

tmp="$(mktemp -d)"
trap 'rm -f "$tmp/audit" "$tmp/replay"; rmdir "$tmp"' EXIT

echo "==> [3/5] Running environment-wide axiom & unsafe-declaration audit (Audit.lean)..."
lake env lean -DautoImplicit=false -DwarningAsError=true Audit.lean | tee "$tmp/audit"

echo "==> [4/5] Replaying compiled proof objects in standalone kernel (leanchecker)..."
lake env leanchecker --verbose DescRepVerify | tee "$tmp/replay"

echo "==> [5/5] Verifying module completeness and zero proof shortcuts..."
"$py" -IB - "$tmp" <<'PY'
import re
import sys
from pathlib import Path

tmp = Path(sys.argv[1])
expected = {"DescRepVerify"} | {
    ".".join(p.with_suffix("").parts) for p in Path("DescRepVerify").rglob("*.lean")
}
audit = (tmp / "audit").read_text()
replay = (tmp / "replay").read_text()

for step, names in [
    ("audit", set(re.findall(r"^(DescRepVerify[\w.]*)\s+\d+ noninternal", audit, re.M))),
    ("replay", set(re.findall(r"^replaying (DescRepVerify[\w.]*)$", replay, re.M))),
]:
    if expected != names:
        raise SystemExit(
            f"Module mismatch in {step}. Missing {expected - names}. Unexpected {names - expected}"
        )

if "PASS  audited" not in audit or "sorryAx" in audit:
    raise SystemExit("Axiom audit did not pass")

forbidden = re.compile(r"\b(sorry|admit|axiom|unsafe|native_decide|sorryAx)\b")
for file in [Path("DescRepVerify.lean"), *Path("DescRepVerify").rglob("*.lean")]:
    m = forbidden.search(file.read_text())
    if m:
        raise SystemExit(f"Prohibited proof shortcut '{m.group(0)}' found in {file}")

print(f"PASS  all {len(expected)} DescRepVerify modules verified (zero shortcuts, audit + kernel replay clean)")
PY

if [[ "${1:-}" == --fresh ]]; then
  echo "==> [Extra] Running full fresh kernel replay in empty environment (leanchecker --fresh)..."
  lake env leanchecker --fresh --verbose DescRepVerify
  echo "PASS  fresh kernel replay with all transitive imports succeeded"
fi
