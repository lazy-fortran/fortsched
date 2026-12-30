#!/bin/bash
# build.sh FORTSCHED_CHECKOUT DEPENDENCIES OUT_DIR: build store_stress with plain
# gcc/gfortran (no fpm), for Linux hosts that only have a compiler.
# DEPENDENCIES holds fortstd and fortrt, like build/dependencies after a build
# with fpm. Module order is found by repeated passes.
set -euo pipefail
src=$(cd "$1" && pwd); dep=$(cd "$2" && pwd); out=$3
mkdir -p "$out/obj"; cd "$out/obj"
gcc -O2 -std=gnu11 -c "$dep"/fortstd/src/*.c
flags="-O2 -fopenmp -DFORTSTD_LINUX -DFORTSTD_POSIX"
pending=("$dep"/fortrt/src/*.f90 "$dep"/fortstd/src/{,gen/,system/}*.f90
    "$dep"/fortstd/src/system/{,none/,posix/,windows/}*.F90 "$src"/src/*.f90)
for pass in $(seq 1 40); do
    next=()
    for f in "${pending[@]}"; do
        gfortran $flags -c "$f" 2>/dev/null || next+=("$f")
    done
    pending=("${next[@]+"${next[@]}"}")
    [ ${#pending[@]} -eq 0 ] && break
done
if [ ${#pending[@]} -ne 0 ]; then gfortran $flags -c "${pending[0]}"; exit 1; fi
rm -f all.a && ar rcs all.a ./*.o
gfortran $flags "$src/test-support/store_stress/store_stress.f90" all.a \
    -o "$out/store_stress"
echo "built $out/store_stress"
