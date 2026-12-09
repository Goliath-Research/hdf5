/*
 * Spec for the Fortran hyperslab block-list query
 * (h5sget_select_hyper_blocklist_f -> h5sget_select_hyper_blocklist_c).
 *
 * The caller buffer holds two rank-length coordinates per block (start and
 * end). That is the size documented by H5Sget_select_hyper_blocklist and the
 * size the Fortran tests allocate (num_blocks * rank * 2). Coordinates are
 * returned in Fortran dimension order and are 1-based.
 *
 * These tests fail while the wrapper walks a rank-by-rank loop, copies more
 * values than that buffer holds, or keeps copying after the library has
 * returned fewer blocks than requested or has failed. They also fail if a
 * requested count whose product with two times the rank overflows the
 * temporary allocation is accepted.
 *
 * Build (from a configured HDF5 tree that has generated H5f90i_gen.h) and run:
 *
 *   cc -std=c11 -I<build>/src -I<src>/src -I<src>/src/H5FDsubfiling \
 *     -I<src>/fortran/src -I<dir-with-H5f90i_gen.h> \
 *     fortran/test/t_h5s_hyper_blocklist_overflow.c fortran/src/H5Sf.c \
 *     <build>/bin/libhdf5.a -lm -ldl -pthread \
 *     -o t_h5s_hyper_blocklist_overflow
 *   ./t_h5s_hyper_blocklist_overflow
 *
 * Each case runs in a child process. A crash, sanitizer abort, or hang past
 * the alarm is a failure. The program exits non-zero while the bug is present.
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <signal.h>
#include <unistd.h>
#include <sys/wait.h>

#include "hdf5.h"
#include "H5f90i_gen.h"

extern int_f h5sget_select_hyper_blocklist_c(hid_t_f *space_id, hsize_t_f *startblock, hsize_t_f *num_blocks,
                                            hsize_t_f *buf);

#define CANARY ((hsize_t)0xA5A5A5A5A5A5A5A5ULL)
#define EXTRA  256

static void
die(const char *msg)
{
    fprintf(stderr, "FAIL: %s\n", msg);
    _exit(1);
}

static void
silence_errors(void)
{
    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
}

/* One hyperslab block on a rank-3 dataspace, matching a dataset a caller
 * would read back out of a file. */
static hid_t
make_rank3_block(void)
{
    hsize_t dims[3]   = {8, 5, 6};
    hsize_t start[3]  = {1, 0, 2};
    hsize_t stride[3] = {1, 1, 1};
    hsize_t count[3]  = {1, 1, 1};
    hsize_t block[3]  = {2, 3, 3};
    hid_t   space     = H5Screate_simple(3, dims, NULL);

    if (space < 0)
        die("H5Screate_simple");
    if (H5Sselect_hyperslab(space, H5S_SELECT_SET, start, stride, count, block) < 0)
        die("H5Sselect_hyperslab");
    return space;
}

/*
 * Call the Fortran wrapper with a buffer of requested * rank * 2 values,
 * which is what a caller allocates, plus a canary tail.
 *
 * On success the prefix must equal the C API block list transposed into
 * Fortran order (reverse each corner, add 1), and only for the blocks the
 * library actually has. Every other slot, including the unused part of the
 * caller buffer and the canary tail, must be unchanged.
 * On failure nothing in the buffer may change.
 */
static void
check_query(hid_t space, hsize_t startblock, hsize_t requested, int expect_ok)
{
    int      rank = H5Sget_simple_extent_ndims(space);
    hsize_t *buf  = NULL;
    hsize_t *cbuf = NULL;
    size_t   logical;
    size_t   produced;
    hsize_t  copied = 0;
    hid_t_f  space_f;
    hsize_t_f start_f, num_f;
    int_f    ret;
    hsize_t  b;

    if (rank <= 0)
        die("H5Sget_simple_extent_ndims");

    if (expect_ok) {
        hssize_t nblocks = H5Sget_select_hyper_nblocks(space);

        if (nblocks < 0)
            die("H5Sget_select_hyper_nblocks");
        if ((hsize_t)nblocks > startblock)
            copied = (hsize_t)nblocks - startblock;
        if (copied > requested)
            copied = requested;
    }

    if (requested != 0 && (requested > (hsize_t)SIZE_MAX / (2u * (hsize_t)rank)))
        die("test requested count does not fit in the caller buffer");
    logical = (size_t)requested * 2u * (size_t)rank;
    buf     = (hsize_t *)malloc((logical + EXTRA) * sizeof(hsize_t));
    if (buf == NULL)
        die("malloc");
    for (size_t i = 0; i < logical + EXTRA; i++)
        buf[i] = CANARY;

    space_f = (hid_t_f)space;
    start_f = (hsize_t_f)startblock;
    num_f   = (hsize_t_f)requested;
    ret     = h5sget_select_hyper_blocklist_c(&space_f, &start_f, &num_f, buf);

    if (!expect_ok) {
        if (ret >= 0)
            die("wrapper returned success for a query that must fail");
        for (size_t i = 0; i < logical + EXTRA; i++) {
            if (buf[i] != CANARY)
                die("wrapper wrote the caller buffer before reporting failure");
        }
        free(buf);
        return;
    }

    if (ret != 0)
        die("wrapper returned an error for a valid hyperslab block list");

    produced = (size_t)copied * 2u * (size_t)rank;
    cbuf     = (hsize_t *)calloc(produced + 1u, sizeof(hsize_t));
    if (cbuf == NULL)
        die("calloc");
    if (copied > 0 && H5Sget_select_hyper_blocklist(space, startblock, copied, cbuf) < 0)
        die("H5Sget_select_hyper_blocklist");

    for (b = 0; b < copied; b++) {
        for (int corner = 0; corner < 2; corner++) {
            for (int d = 0; d < rank; d++) {
                size_t  dst = ((size_t)b * 2u + (size_t)corner) * (size_t)rank + (size_t)d;
                size_t  src = ((size_t)b * 2u + (size_t)corner) * (size_t)rank + (size_t)(rank - 1 - d);
                hsize_t expect = cbuf[src] + 1u;

                if (buf[dst] != expect)
                    die("block coordinate does not match the C API in Fortran order");
            }
        }
    }
    for (size_t i = produced; i < logical + EXTRA; i++) {
        if (buf[i] != CANARY)
            die("wrapper wrote past the blocks the library returned");
    }
    free(cbuf);
    free(buf);
}

/* Rank comes from the file. The application then selects one hyperslab and
 * asks for the block list with the documented buffer size. */
static void
test_rank3_file(void)
{
    const char *path = "/tmp/h5s_hyper_blocklist_rank3.h5";
    hsize_t     dims[3] = {8, 5, 6};
    hid_t       file, space, dset;
    hssize_t    nblocks;

    silence_errors();
    file = H5Fcreate(path, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (file < 0)
        die("H5Fcreate");
    space = H5Screate_simple(3, dims, NULL);
    if (space < 0)
        die("H5Screate_simple");
    dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, space, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if (dset < 0)
        die("H5Dcreate2");
    H5Dclose(dset);
    H5Sclose(space);
    H5Fclose(file);

    file = H5Fopen(path, H5F_ACC_RDONLY, H5P_DEFAULT);
    if (file < 0)
        die("H5Fopen");
    dset = H5Dopen2(file, "dset", H5P_DEFAULT);
    if (dset < 0)
        die("H5Dopen2");
    space = H5Dget_space(dset);
    if (space < 0)
        die("H5Dget_space");
    if (H5Sget_simple_extent_ndims(space) != 3)
        die("dataset rank read from the file is not 3");

    {
        hsize_t start[3]  = {1, 0, 2};
        hsize_t stride[3] = {1, 1, 1};
        hsize_t count[3]  = {1, 1, 1};
        hsize_t block[3]  = {2, 3, 3};

        if (H5Sselect_hyperslab(space, H5S_SELECT_SET, start, stride, count, block) < 0)
            die("H5Sselect_hyperslab");
    }
    nblocks = H5Sget_select_hyper_nblocks(space);
    if (nblocks != 1)
        die("expected one hyperslab block");
    check_query(space, 0, (hsize_t)nblocks, 1);

    H5Sclose(space);
    H5Dclose(dset);
    H5Fclose(file);
    remove(path);
}

static void
test_rank4_one_block(void)
{
    hsize_t dims[4]   = {4, 4, 4, 4};
    hsize_t start[4]  = {0, 1, 0, 1};
    hsize_t stride[4] = {1, 1, 1, 1};
    hsize_t count[4]  = {1, 1, 1, 1};
    hsize_t block[4]  = {2, 2, 2, 2};
    hid_t   space;

    silence_errors();
    space = H5Screate_simple(4, dims, NULL);
    if (space < 0)
        die("H5Screate_simple");
    if (H5Sselect_hyperslab(space, H5S_SELECT_SET, start, stride, count, block) < 0)
        die("H5Sselect_hyperslab");
    if (H5Sget_select_hyper_nblocks(space) != 1)
        die("expected one block");
    check_query(space, 0, 1, 1);
    H5Sclose(space);
}

static void
test_rank3_two_blocks(void)
{
    hsize_t dims[3]   = {8, 4, 4};
    hsize_t start[3]  = {0, 0, 0};
    hsize_t stride[3] = {3, 1, 1};
    hsize_t count[3]  = {2, 1, 1};
    hsize_t block[3]  = {2, 2, 2};
    hid_t   space;

    silence_errors();
    space = H5Screate_simple(3, dims, NULL);
    if (space < 0)
        die("H5Screate_simple");
    if (H5Sselect_hyperslab(space, H5S_SELECT_SET, start, stride, count, block) < 0)
        die("H5Sselect_hyperslab");
    if (H5Sget_select_hyper_nblocks(space) != 2)
        die("expected two blocks");
    check_query(space, 0, 2, 1);
    H5Sclose(space);
}

/* Rank 2 is the size the nested loop happens to match. It must keep working. */
static void
test_rank2_one_block(void)
{
    hsize_t dims[2]   = {10, 10};
    hsize_t start[2]  = {0, 0};
    hsize_t stride[2] = {1, 1};
    hsize_t count[2]  = {1, 1};
    hsize_t block[2]  = {5, 4};
    hid_t   space;

    silence_errors();
    space = H5Screate_simple(2, dims, NULL);
    if (space < 0)
        die("H5Screate_simple");
    if (H5Sselect_hyperslab(space, H5S_SELECT_SET, start, stride, count, block) < 0)
        die("H5Sselect_hyperslab");
    check_query(space, 0, 1, 1);
    H5Sclose(space);
}

/* Rank 1 still has two coordinates (start and end) per block. */
static void
test_rank1_one_block(void)
{
    hsize_t dims[1]   = {10};
    hsize_t start[1]  = {2};
    hsize_t stride[1] = {1};
    hsize_t count[1]  = {1};
    hsize_t block[1]  = {4};
    hid_t   space;

    silence_errors();
    space = H5Screate_simple(1, dims, NULL);
    if (space < 0)
        die("H5Screate_simple");
    if (H5Sselect_hyperslab(space, H5S_SELECT_SET, start, stride, count, block) < 0)
        die("H5Sselect_hyperslab");
    check_query(space, 0, 1, 1);
    H5Sclose(space);
}

/* Asking for more blocks than the selection contains must not fill the
 * extra caller slots from the unfilled temporary buffer. */
static void
test_fewer_blocks_than_requested(void)
{
    hid_t space;

    silence_errors();
    space = make_rank3_block();
    if (H5Sget_select_hyper_nblocks(space) != 1)
        die("expected one block");
    check_query(space, 0, 4, 1);
    H5Sclose(space);
}

/* startblock past the last block yields an empty list and must not write. */
static void
test_startblock_past_end(void)
{
    hid_t space;

    silence_errors();
    space = make_rank3_block();
    check_query(space, 5, 1, 1);
    H5Sclose(space);
}

/* A dataspace that is not a hyperslab must fail without touching the buffer.
 * The copy runs today even though H5Sget_select_hyper_blocklist fails. */
static void
test_all_selection_writes_nothing(void)
{
    hsize_t dims[3] = {4, 4, 4};
    hid_t   space   = H5Screate_simple(3, dims, NULL);

    silence_errors();
    if (space < 0)
        die("H5Screate_simple");
    if (H5Sget_select_type(space) == H5S_SEL_HYPERSLABS)
        die("fresh dataspace unexpectedly has a hyperslab selection");
    check_query(space, 0, 1, 0);
    H5Sclose(space);
}

/* num_blocks * 2 * rank overflows hsize_t, so the temporary malloc size wraps. */
static void
test_reject_element_count_overflow(void)
{
    hid_t     space = make_rank3_block();
    hsize_t_f num   = (hsize_t_f)(UINT64_MAX / 6u) + 1u;
    hsize_t_f start = 0;
    hid_t_f   space_f;
    hsize_t   buf[8];
    int_f     ret;
    int       i;

    silence_errors();
    for (i = 0; i < 8; i++)
        buf[i] = CANARY;
    space_f = (hid_t_f)space;
    ret     = h5sget_select_hyper_blocklist_c(&space_f, &start, &num, buf);
    if (ret >= 0)
        die("wrapper accepted a block count whose allocation size overflows");
    for (i = 0; i < 8; i++) {
        if (buf[i] != CANARY)
            die("wrapper wrote the caller buffer after an overflowing count");
    }
    H5Sclose(space);
}

/* num_blocks * 2 * rank fits in hsize_t, but times sizeof(hsize_t) does not. */
static void
test_reject_byte_count_overflow(void)
{
    hid_t     space = make_rank3_block();
    hsize_t   max_elements = (hsize_t)(SIZE_MAX / sizeof(hsize_t));
    hsize_t_f num          = (hsize_t_f)(max_elements / 6u) + 1u;
    hsize_t_f start        = 0;
    hid_t_f   space_f;
    hsize_t   buf[8];
    int_f     ret;
    int       i;
    hsize_t   elements;

    silence_errors();
    elements = (hsize_t)num * 6u;
    if (elements < (hsize_t)num)
        die("this case is supposed to overflow the byte size, not the element count");
    if (elements <= max_elements)
        die("byte size does not overflow");

    for (i = 0; i < 8; i++)
        buf[i] = CANARY;
    space_f = (hid_t_f)space;
    ret     = h5sget_select_hyper_blocklist_c(&space_f, &start, &num, buf);
    if (ret >= 0)
        die("wrapper accepted a block count whose byte allocation overflows");
    for (i = 0; i < 8; i++) {
        if (buf[i] != CANARY)
            die("wrapper wrote the caller buffer after an overflowing allocation");
    }
    H5Sclose(space);
}

static int
run_case(const char *name, void (*fn)(void))
{
    pid_t pid = fork();
    int   status;

    if (pid < 0) {
        perror("fork");
        return 1;
    }
    if (pid == 0) {
        signal(SIGALRM, SIG_DFL);
        alarm(3);
        fn();
        _exit(0);
    }
    if (waitpid(pid, &status, 0) < 0) {
        perror("waitpid");
        return 1;
    }
    if (WIFEXITED(status) && WEXITSTATUS(status) == 0) {
        printf("PASS %s\n", name);
        return 0;
    }
    if (WIFSIGNALED(status))
        printf("FAIL %s (signal %d)\n", name, WTERMSIG(status));
    else
        printf("FAIL %s (exit %d)\n", name, WIFEXITED(status) ? WEXITSTATUS(status) : -1);
    return 1;
}

int
main(void)
{
    int failed = 0;

    failed += run_case("rank3_file_hyperslab_blocklist", test_rank3_file);
    failed += run_case("rank4_one_block", test_rank4_one_block);
    failed += run_case("rank3_two_blocks", test_rank3_two_blocks);
    failed += run_case("rank2_one_block", test_rank2_one_block);
    failed += run_case("rank1_one_block", test_rank1_one_block);
    failed += run_case("fewer_blocks_than_requested", test_fewer_blocks_than_requested);
    failed += run_case("startblock_past_end", test_startblock_past_end);
    failed += run_case("all_selection_writes_nothing", test_all_selection_writes_nothing);
    failed += run_case("reject_element_count_overflow", test_reject_element_count_overflow);
    failed += run_case("reject_byte_count_overflow", test_reject_byte_count_overflow);

    if (failed) {
        printf("%d test(s) failed\n", failed);
        return 1;
    }
    printf("all tests passed\n");
    return 0;
}
