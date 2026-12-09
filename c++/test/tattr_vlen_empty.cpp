/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
 * Copyright by The HDF Group.                                               *
 * All rights reserved.                                                      *
 *                                                                           *
 * This file is part of HDF5.  The full HDF5 copyright notice, including     *
 * terms governing use, modification, and redistribution, is contained in    *
 * the LICENSE file, which can be found at the root of the source code       *
 * distribution tree, or in https://www.hdfgroup.org/licenses.               *
 * If you do not have access to either file, you may request a copy from     *
 * help@hdfgroup.org.                                                        *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */

/*
 * Tests for C++ variable-length string reads of attributes and datasets
 * whose dataspace has no elements, or whose element is the nil string.
 *
 * A correct reader returns an empty H5std_string and does not construct a
 * C++ string from an uninitialized or null pointer. These cases fail while
 * that bug is present.
 */

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <exception>
#include <string>
#include <sys/wait.h>
#include <unistd.h>

#include "H5Cpp.h"
#include "hdf5.h"

namespace {

const char *kDir = "/tmp/hdf5-vlen-empty";

void
silence_errors()
{
    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
}

// Fill the stack so an uninitialized pointer in the callee is not a
// leftover null. A correct reader overwrites that slot before using it.
__attribute__((noinline)) void
spray_stack()
{
    volatile unsigned char buf[32 * 1024];
    for (size_t i = 0; i < sizeof(buf); i++)
        buf[i] = 0x41;
}

hid_t
vlen_type()
{
    hid_t type = H5Tcopy(H5T_C_S1);
    if (type < 0 || H5Tset_size(type, H5T_VARIABLE) < 0)
        return H5I_INVALID_HID;
    return type;
}

void
expect_ok(herr_t status, const char *what)
{
    if (status < 0) {
        std::fprintf(stderr, "setup failed: %s\n", what);
        std::exit(2);
    }
}

void
write_attr(const char *path, hid_t space, const char *value, bool write_value)
{
    silence_errors();
    hid_t file = H5Fcreate(path, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    hid_t type = vlen_type();
    expect_ok(file < 0 || type < 0 ? -1 : 0, "create file or type");
    hid_t attr = H5Acreate2(file, "attr", type, space, H5P_DEFAULT, H5P_DEFAULT);
    expect_ok(attr < 0 ? -1 : 0, "H5Acreate2");
    if (write_value) {
        const char *stored = value;
        expect_ok(H5Awrite(attr, type, &stored), "H5Awrite");
    }
    expect_ok(H5Aclose(attr), "H5Aclose");
    expect_ok(H5Tclose(type), "H5Tclose");
    expect_ok(H5Fclose(file), "H5Fclose");
    expect_ok(H5Sclose(space), "H5Sclose");
}

void
write_dset(const char *path, hid_t space, const char *value, bool write_value)
{
    silence_errors();
    hid_t file = H5Fcreate(path, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    hid_t type = vlen_type();
    expect_ok(file < 0 || type < 0 ? -1 : 0, "create file or type");
    hid_t dset = H5Dcreate2(file, "dset", type, space, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    expect_ok(dset < 0 ? -1 : 0, "H5Dcreate2");
    if (write_value) {
        const char *stored = value;
        expect_ok(H5Dwrite(dset, type, H5S_ALL, H5S_ALL, H5P_DEFAULT, &stored), "H5Dwrite");
    }
    expect_ok(H5Dclose(dset), "H5Dclose");
    expect_ok(H5Tclose(type), "H5Tclose");
    expect_ok(H5Fclose(file), "H5Fclose");
    expect_ok(H5Sclose(space), "H5Sclose");
}

H5::StrType
cxx_vlen()
{
    return H5::StrType(0, H5T_VARIABLE);
}

// Read must yield exactly `expected` and must not throw.
int
read_attr_expect(const char *path, const char *expected)
{
    silence_errors();
    H5::H5File     file(path, H5F_ACC_RDONLY);
    H5::Attribute  attr = file.openAttribute("attr");
    H5::StrType    type = cxx_vlen();
    H5std_string   got("SENTINEL");

    spray_stack();
    attr.read(type, got);
    if (got != expected) {
        std::fprintf(stderr, "attribute read returned \"%s\", expected \"%s\"\n", got.c_str(), expected);
        return 1;
    }
    return 0;
}

int
read_dset_expect(const char *path, const char *expected)
{
    silence_errors();
    H5::H5File    file(path, H5F_ACC_RDONLY);
    H5::DataSet   dset = file.openDataSet("dset");
    H5::StrType   type = cxx_vlen();
    H5std_string  got("SENTINEL");

    spray_stack();
    dset.read(got, type);
    if (got != expected) {
        std::fprintf(stderr, "dataset read returned \"%s\", expected \"%s\"\n", got.c_str(), expected);
        return 1;
    }
    return 0;
}

int
attr_normal()
{
    std::string path = std::string(kDir) + "/attr-normal.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_attr(path.c_str(), space, "hello", true);
    return read_attr_expect(path.c_str(), "hello");
}

int
attr_empty()
{
    std::string path = std::string(kDir) + "/attr-empty.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_attr(path.c_str(), space, "", true);
    return read_attr_expect(path.c_str(), "");
}

int
attr_nil()
{
    std::string path = std::string(kDir) + "/attr-nil.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_attr(path.c_str(), space, NULL, true);
    return read_attr_expect(path.c_str(), "");
}

int
attr_null_space()
{
    std::string path = std::string(kDir) + "/attr-null-space.h5";
    hid_t       space = H5Screate(H5S_NULL);
    write_attr(path.c_str(), space, NULL, false);
    return read_attr_expect(path.c_str(), "");
}

int
attr_zero_dim()
{
    std::string path = std::string(kDir) + "/attr-zero-dim.h5";
    hsize_t     dim  = 0;
    hid_t       space = H5Screate_simple(1, &dim, NULL);
    write_attr(path.c_str(), space, NULL, false);
    return read_attr_expect(path.c_str(), "");
}

int
attr_unwritten()
{
    std::string path = std::string(kDir) + "/attr-unwritten.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_attr(path.c_str(), space, NULL, false);
    return read_attr_expect(path.c_str(), "");
}

int
dset_normal()
{
    std::string path = std::string(kDir) + "/dset-normal.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_dset(path.c_str(), space, "hello", true);
    return read_dset_expect(path.c_str(), "hello");
}

int
dset_empty()
{
    std::string path = std::string(kDir) + "/dset-empty.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_dset(path.c_str(), space, "", true);
    return read_dset_expect(path.c_str(), "");
}

int
dset_nil()
{
    std::string path = std::string(kDir) + "/dset-nil.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_dset(path.c_str(), space, NULL, true);
    return read_dset_expect(path.c_str(), "");
}

int
dset_null_space()
{
    std::string path = std::string(kDir) + "/dset-null-space.h5";
    hid_t       space = H5Screate(H5S_NULL);
    write_dset(path.c_str(), space, NULL, false);
    return read_dset_expect(path.c_str(), "");
}

int
dset_zero_dim()
{
    std::string path = std::string(kDir) + "/dset-zero-dim.h5";
    hsize_t     dim  = 0;
    hid_t       space = H5Screate_simple(1, &dim, NULL);
    write_dset(path.c_str(), space, NULL, false);
    return read_dset_expect(path.c_str(), "");
}

int
dset_unwritten()
{
    std::string path = std::string(kDir) + "/dset-unwritten.h5";
    hid_t       space = H5Screate(H5S_SCALAR);
    write_dset(path.c_str(), space, NULL, false);
    return read_dset_expect(path.c_str(), "");
}

struct Case {
    const char *name;
    int (*fn)();
};

const Case kCases[] = {
    {"attr_normal", attr_normal},
    {"attr_empty", attr_empty},
    {"attr_nil", attr_nil},
    {"attr_null_space", attr_null_space},
    {"attr_zero_dim", attr_zero_dim},
    {"attr_unwritten", attr_unwritten},
    {"dset_normal", dset_normal},
    {"dset_empty", dset_empty},
    {"dset_nil", dset_nil},
    {"dset_null_space", dset_null_space},
    {"dset_zero_dim", dset_zero_dim},
    {"dset_unwritten", dset_unwritten},
};

int
run_one(const Case &test)
{
    pid_t pid = fork();
    if (pid < 0) {
        std::perror("fork");
        return 1;
    }
    if (pid == 0) {
        int rc = 1;
        try {
            rc = test.fn();
        }
        catch (const std::exception &ex) {
            std::fprintf(stderr, "%s: exception: %s\n", test.name, ex.what());
            rc = 1;
        }
        catch (...) {
            std::fprintf(stderr, "%s: unknown exception\n", test.name);
            rc = 1;
        }
        _exit(rc);
    }

    int status = 0;
    if (waitpid(pid, &status, 0) < 0) {
        std::perror("waitpid");
        return 1;
    }
    if (WIFSIGNALED(status)) {
        std::fprintf(stderr, "FAIL %s: killed by signal %d\n", test.name, WTERMSIG(status));
        return 1;
    }
    if (!WIFEXITED(status) || WEXITSTATUS(status) != 0) {
        std::fprintf(stderr, "FAIL %s: exit %d\n", test.name, WIFEXITED(status) ? WEXITSTATUS(status) : -1);
        return 1;
    }
    std::printf("PASS %s\n", test.name);
    return 0;
}

} // namespace

int
main(int argc, char **argv)
{
    if (std::system("mkdir -p /tmp/hdf5-vlen-empty") != 0) {
        std::fprintf(stderr, "cannot create work directory\n");
        return 2;
    }

    // One name runs that case in this process so a crash is visible.
    // No name runs every case in its own process.
    if (argc == 2) {
        for (const Case &test : kCases) {
            if (std::strcmp(argv[1], test.name) != 0)
                continue;
            int rc = 1;
            try {
                rc = test.fn();
            }
            catch (const std::exception &ex) {
                std::fprintf(stderr, "%s: exception: %s\n", test.name, ex.what());
                return 1;
            }
            catch (...) {
                std::fprintf(stderr, "%s: unknown exception\n", test.name);
                return 1;
            }
            if (rc == 0)
                std::printf("PASS %s\n", test.name);
            return rc;
        }
        std::fprintf(stderr, "unknown case %s\n", argv[1]);
        return 2;
    }

    int failed = 0;
    for (const Case &test : kCases)
        failed += run_one(test);

    if (failed) {
        std::fprintf(stderr, "%d case(s) failed\n", failed);
        return 1;
    }
    std::printf("all cases passed\n");
    return 0;
}
