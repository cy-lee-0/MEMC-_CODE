#!/usr/bin/env bash
# Offline logic test of Modulator_New_method_v2.f (needs gfortran, python3).
# This is NOT a PSCAD/EMTDC validation: the driver uses a simplified
# current-source arm model (see driver.f90 header).
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
SRC="$HERE/../../Modulator_New_method_v2.f"
OUT="$(mktemp -d)"
FF="-O2 -ffixed-form -ffixed-line-length-72 -Werror=line-truncation"

python3 -I "$HERE/lint.py" "$SRC"
gfortran -c "$HERE/psenv.f90" -J "$OUT" -o "$OUT/psenv.o"

build () {
  local name=$1; shift
  python3 -I "$HERE/convert.py" "$SRC" "$OUT/$name.f" MODSTEP "$@" >/dev/null
  gfortran $FF -I "$OUT" -c "$OUT/$name.f" -o "$OUT/$name.o"
  gfortran -O2 -ffree-line-length-none -I "$OUT" "$OUT/psenv.o" \
    "$OUT/$name.o" "$HERE/driver.f90" -J "$OUT" -o "$OUT/run_$name"
}

build base E_ON=9.0
build prop
build nosi ALLOW_SI_PWM=0
build eps0 EPS_D_PN=1.0E-6 EPS_S_PN=1.0E-6 EPS_D_Z=1.0E-6 EPS_S_Z=1.0E-6

"$OUT/run_base" 1.0 0.0 "base NL-PWM only (E_ON=9)"
"$OUT/run_prop" 1.0 0.0 "proposed, default constants"
"$OUT/run_prop" 1.0 -8.0 "proposed, SiC-SMs start at 117 V"
"$OUT/run_nosi" 1.0 0.0 "proposed, ALLOW_SI_PWM=0"
"$OUT/run_eps0" 1.0 0.0 "proposed, EPS=1e-6 (filter rejects all)"
