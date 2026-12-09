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
 * tvlstr_empty_nil.cpp
 *
 * Spec for DataSet::read(H5std_string) and Attribute::read(H5std_string)
 * on variable-length strings. These tests fail until both readers treat an
 * empty selection and a nil element as an empty string and do not free a
 * pointer the read did not allocate.
 *
 * A variable-length string dataset or attribute with no selected elements
 * makes H5Dread / H5Aread return success without writing the caller's
 * pointer. A nil element, including the default fill of an unwritten
 * scalar dataset, writes a null pointer. The readers must not build a
 * std::string from either value and must not pass either value to free.
 *
 * Covered readers:
 *   H5::DataSet::read(H5std_string &, ...)   (default dataspace and an
 *                                            explicit empty selection)
 *   H5::Attribute::read(const DataType &, H5std_string &)
 * Layouts covered for the empty dataset: contiguous, compact, chunked,
 * and H5S_NULL. No other C++ API reads one variable-length string through
 * this pair of helpers.
 */

#include <H5Cpp.h>

#include <cstdio>
#include <cstring>
#include <string>
#include <sys/wait.h>
#include <unistd.h>
#include <stdint.h>

using namespace H5;

static const char *FILE_NAME = "tvlstr_empty_nil.h5";

/* Leave a known non-null pointer pattern on the stack so an uninitialized
 * slot in the reader cannot accidentally be a null or a live heap address.
 * Several small frames cover the reader's frame without one large object. */
static void
poison_frames(int depth)
{
    volatile uintptr_t slot[64];
    int                i;

    for (i = 0; i < 64; i++)
        slot[i] = static_cast<uintptr_t>(0x41);
    if (depth > 0)
        poison_frames(depth - 1);
    /* Keep this frame's stores live until the nested calls return. */
    if (slot[0] == static_cast<uintptr_t>(0))
        fprintf(stderr, "poison\n");
}

static void
poison_stack(void)
{
    poison_frames(64);
}

enum CaseKind { CASE_DATASET, CASE_DATASET_NONE, CASE_ATTRIBUTE };

struct Case {
    const char *name;
    const char *obj;
    CaseKind    kind;
    const char *expect;
};

static const Case CASES[] = {
    {"dataset_zero_extent_contiguous", "empty_contig", CASE_DATASET, ""},
    {"dataset_zero_extent_compact", "empty_compact", CASE_DATASET, ""},
    {"dataset_zero_extent_chunked", "empty_chunked", CASE_DATASET, ""},
    {"dataset_null_dataspace", "empty_null", CASE_DATASET, ""},
    {"dataset_nil_element", "nil", CASE_DATASET, ""},
    {"dataset_unwritten_scalar", "unwritten", CASE_DATASET, ""},
    {"dataset_empty_selection", "hello", CASE_DATASET_NONE, ""},
    {"dataset_empty_c_string", "empty_c", CASE_DATASET, ""},
    {"dataset_roundtrip", "hello", CASE_DATASET, "hello"},
    {"attribute_zero_extent", "empty_attr", CASE_ATTRIBUTE, ""},
    {"attribute_nil_element", "nil_attr", CASE_ATTRIBUTE, ""},
    {"attribute_unwritten", "unwritten_attr", CASE_ATTRIBUTE, ""},
    {"attribute_empty_c_string", "empty_c_attr", CASE_ATTRIBUTE, ""},
    {"attribute_roundtrip", "hello_attr", CASE_ATTRIBUTE, "hello"},
};

static void
create_file(void)
{
    H5File             file(FILE_NAME, H5F_ACC_TRUNC);
    StrType            vlst(0, H5T_VARIABLE);
    hsize_t            zero = 0;
    hsize_t            unlimited = H5S_UNLIMITED;
    DataSpace          empty_space(1, &zero);
    DataSpace          chunk_space(1, &zero, &unlimited);
    DataSpace          scalar(H5S_SCALAR);
    DataSpace          null_space(H5S_NULL);
    DSetCreatPropList  compact;
    DSetCreatPropList  chunked;
    hsize_t            chunk_dim = 1;
    const char        *nil       = NULL;
    const char        *empty_c   = "";
    H5std_string       hello     = "hello";
    Group              root      = file.openGroup("/");

    compact.setLayout(H5D_COMPACT);
    chunked.setChunk(1, &chunk_dim);

    file.createDataSet("empty_contig", vlst, empty_space);
    file.createDataSet("empty_compact", vlst, empty_space, compact);
    file.createDataSet("empty_chunked", vlst, chunk_space, chunked);
    file.createDataSet("empty_null", vlst, null_space);

    DataSet nil_ds = file.createDataSet("nil", vlst, scalar);
    nil_ds.write(&nil, vlst);

    file.createDataSet("unwritten", vlst, scalar);

    DataSet empty_c_ds = file.createDataSet("empty_c", vlst, scalar);
    empty_c_ds.write(&empty_c, vlst);

    DataSet hello_ds = file.createDataSet("hello", vlst, scalar);
    hello_ds.write(hello, vlst);

    root.createAttribute("empty_attr", vlst, empty_space);

    Attribute nil_attr = root.createAttribute("nil_attr", vlst, scalar);
    nil_attr.write(vlst, &nil);

    root.createAttribute("unwritten_attr", vlst, scalar);

    Attribute empty_c_attr = root.createAttribute("empty_c_attr", vlst, scalar);
    empty_c_attr.write(vlst, &empty_c);

    Attribute hello_attr = root.createAttribute("hello_attr", vlst, scalar);
    hello_attr.write(vlst, hello);
}

/* Read one object. Exit status: 0 match, 2 wrong value, 3 HDF5 exception,
 * 4 other exception. A signal means the reader dereferenced or freed a
 * pointer it did not own. */
static int
read_one(const Case &item)
{
    try {
        H5File       file(FILE_NAME, H5F_ACC_RDONLY);
        StrType      memtype(0, H5T_VARIABLE);
        H5std_string out = "SENTINEL";

        if (item.kind == CASE_ATTRIBUTE) {
            Group     root = file.openGroup("/");
            Attribute attr = root.openAttribute(item.obj);
            poison_stack();
            attr.read(memtype, out);
        }
        else {
            DataSet ds = file.openDataSet(item.obj);
            if (item.kind == CASE_DATASET_NONE) {
                DataSpace mem        = ds.getSpace();
                DataSpace file_space = ds.getSpace();
                mem.selectNone();
                file_space.selectNone();
                poison_stack();
                ds.read(out, memtype, mem, file_space);
            }
            else {
                poison_stack();
                ds.read(out, memtype);
            }
        }

        if (out != item.expect) {
            fprintf(stderr, "%s: got \"%s\" (len %zu), expected \"%s\"\n", item.name, out.c_str(),
                    out.size(), item.expect);
            return 2;
        }
        return 0;
    }
    catch (const Exception &e) {
        fprintf(stderr, "%s: HDF5 exception: %s\n", item.name, e.getCDetailMsg());
        return 3;
    }
    catch (const std::exception &e) {
        fprintf(stderr, "%s: C++ exception: %s\n", item.name, e.what());
        return 4;
    }
}

int
main(void)
{
    int failures = 0;
    size_t n;
    size_t i;

    try {
        create_file();
    }
    catch (const std::exception &e) {
        fprintf(stderr, "failed to create %s: %s\n", FILE_NAME, e.what());
        return 1;
    }

    n = sizeof(CASES) / sizeof(CASES[0]);
    for (i = 0; i < n; i++) {
        pid_t pid = fork();
        int   status;

        if (pid < 0) {
            perror("fork");
            failures++;
            continue;
        }
        if (pid == 0)
            _exit(read_one(CASES[i]));

        status = 0;
        if (waitpid(pid, &status, 0) < 0) {
            perror("waitpid");
            failures++;
            continue;
        }
        if (WIFSIGNALED(status)) {
            fprintf(stderr, "FAIL %s: reader terminated by signal %d\n", CASES[i].name, WTERMSIG(status));
            failures++;
        }
        else if (!WIFEXITED(status) || WEXITSTATUS(status) != 0) {
            fprintf(stderr, "FAIL %s: reader exit %d\n", CASES[i].name,
                    WIFEXITED(status) ? WEXITSTATUS(status) : -1);
            failures++;
        }
        else
            fprintf(stderr, "PASS %s\n", CASES[i].name);
    }

    remove(FILE_NAME);

    if (failures != 0) {
        fprintf(stderr, "%d case(s) failed\n", failures);
        return 1;
    }
    fprintf(stderr, "all %zu cases passed\n", n);
    return 0;
}
