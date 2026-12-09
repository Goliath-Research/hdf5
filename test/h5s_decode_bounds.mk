# Build and run the dataspace-decode bounds tests.
#
#   cmake -S . -B /tmp/hdf5-build -DCMAKE_BUILD_TYPE=RelWithDebInfo \
#     -DHDF5_BUILD_CPP_LIB=OFF -DHDF5_BUILD_FORTRAN=OFF -DHDF5_BUILD_JAVA=OFF \
#     -DHDF5_BUILD_TOOLS=OFF -DHDF5_BUILD_EXAMPLES=OFF -DBUILD_TESTING=OFF \
#     -DHDF5_BUILD_UTILS=OFF -DHDF5_ENABLE_PARALLEL=OFF
#   cmake --build /tmp/hdf5-build --target hdf5-static
#   make -C test -f h5s_decode_bounds.mk HDF5_BUILD=/tmp/hdf5-build test
#
# The tests fail while H5S_decode passes SIZE_MAX into selection decoding.

HDF5_SRC   ?= ..
HDF5_BUILD ?= /tmp/hdf5-build
CC         ?= gcc
CFLAGS     ?= -g -O1 -Wall -Wextra

INCLUDES := -I$(HDF5_SRC)/src -I$(HDF5_SRC)/src/H5FDsubfiling -I$(HDF5_BUILD)/src
LIBS     := $(HDF5_BUILD)/bin/libhdf5.a -lm -ldl -lpthread

.PHONY: test clean

h5s_decode_bounds: h5s_decode_bounds.c
	$(CC) $(CFLAGS) $(INCLUDES) $< $(LIBS) -o $@

test: h5s_decode_bounds
	./h5s_decode_bounds all

clean:
	rm -f h5s_decode_bounds
