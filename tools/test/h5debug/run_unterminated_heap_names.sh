#!/bin/sh
# Build and run the unterminated local-heap name tests against h5debug.
#
# These tests fail while symbol names and soft-link targets are printed with
# an unbounded %s. They pass once those prints stay inside the heap block.
#
# Usage:
#   tools/test/h5debug/run_unterminated_heap_names.sh [build-dir]
#
# build-dir defaults to /tmp/hdf5-build and must already contain bin/h5debug
# and bin/libhdf5.a from a CMake build with tools enabled. Example configure:
#
#   cmake -S . -B /tmp/hdf5-build \
#     -DCMAKE_BUILD_TYPE=RelWithDebInfo -DBUILD_SHARED_LIBS=OFF \
#     -DHDF5_BUILD_CPP_LIB=OFF -DHDF5_BUILD_FORTRAN=OFF -DHDF5_BUILD_JAVA=OFF \
#     -DHDF5_BUILD_HL_LIB=OFF -DHDF5_BUILD_TOOLS=ON -DBUILD_TESTING=OFF \
#     -DHDF5_BUILD_EXAMPLES=OFF
#   cmake --build /tmp/hdf5-build --target h5debug -j"$(nproc)"
#   tools/test/h5debug/run_unterminated_heap_names.sh /tmp/hdf5-build
set -eu

ROOT=$(CDPATH= cd -- "$(dirname "$0")/../../.." && pwd)
BUILD=${1:-/tmp/hdf5-build}
SRC="$ROOT/tools/test/h5debug"
H5DEBUG="$BUILD/bin/h5debug"
LIB="$BUILD/bin/libhdf5.a"
WORK=$(mktemp -d)

if [ ! -x "$H5DEBUG" ] || [ ! -f "$LIB" ]; then
    echo "h5debug or libhdf5.a not found under $BUILD/bin" >&2
    exit 2
fi

cc -std=c11 -fPIC -shared -o "$WORK/guard_malloc.so" "$SRC/guard_malloc.c" -ldl
cc -std=c11 -D_GNU_SOURCE \
    -I"$ROOT/src" -I"$ROOT/src/H5FDsubfiling" -I"$BUILD/src" \
    -o "$WORK/test_unterminated_heap_names" \
    "$SRC/test_unterminated_heap_names.c" "$LIB" -lm -ldl

"$WORK/test_unterminated_heap_names" "$H5DEBUG" "$WORK/guard_malloc.so"
status=$?
rm -rf "$WORK"
exit "$status"
