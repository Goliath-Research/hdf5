#!/bin/sh
# Run the subfiling driver-info bounds tests.
# libhdf5 and this test must be built with AddressSanitizer; see the comments
# in t_subfiling_drvinfo_bounds.c. The negative modes exit 0 only when H5Fopen
# rejects the file without an out-of-bounds read. They fail while the decoder
# trusts the prefix length.
set -eu

ROOT=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
BUILD=${HDF5_BUILD:-"$ROOT/build"}
SRC=${HDF5_SRC:-"$ROOT"}

cc=${CC:-mpicc}
"$cc" -fsanitize=address -fno-omit-frame-pointer -g -O1 \
    -I"$SRC/src" -I"$SRC/src/H5FDsubfiling" -I"$BUILD/src" \
    -o "$BUILD/t_subfiling_drvinfo_bounds" \
    "$SRC/testpar/t_subfiling_drvinfo_bounds.c" \
    -L"$BUILD/bin" -lhdf5 -Wl,-rpath,"$BUILD/bin"

export LD_LIBRARY_PATH="$BUILD/bin${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export ASAN_OPTIONS="${ASAN_OPTIONS:-halt_on_error=1:abort_on_error=1:detect_leaks=0}"
export OMPI_ALLOW_RUN_AS_ROOT=1
export OMPI_ALLOW_RUN_AS_ROOT_CONFIRM=1

bin="$BUILD/t_subfiling_drvinfo_bounds"
fail=0
for mode in control roundtrip prefix short nested; do
    echo "== $mode =="
    if "$bin" "$mode"; then
        echo "PASS $mode"
    else
        echo "FAIL $mode (exit $?)"
        fail=1
    fi
done
exit "$fail"
