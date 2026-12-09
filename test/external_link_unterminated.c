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
 * External link values are two NUL-terminated strings packed after a
 * version byte. These tests build values that omit one or both terminators
 * and require every reader that treats the value as C strings to reject
 * the link instead of measuring it with strlen (or printf %s).
 *
 * Each case runs in its own process. A heap over-read aborts that process
 * under AddressSanitizer; without a sanitizer the case still fails if
 * traversal starts or an external file is opened from the stored bytes.
 *
 * Run (library and this file built with -fsanitize=address):
 *   ASAN_OPTIONS=detect_leaks=0:halt_on_error=1:abort_on_error=1 \
 *     ./external_link_unterminated
 * The program exits non-zero while the over-read is present.
 */

#include "hdf5.h"

#include "H5private.h"
#include "H5CXprivate.h"
#include "H5Fprivate.h"
#include "H5Oprivate.h"
#include "H5VLnative.h"
#include "H5VLprivate.h"

#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <unistd.h>

#define GROUP_NAME  "g"
#define LINK_NAME   "lnk"
#define LINK_PATH   "g/lnk"
#define THROUGH_PATH "g/lnk/extra"

#define FILE_VALID  "elink_unterminated_valid.h5"
#define FILE_BAD    "elink_unterminated_bad.h5"
#define FILE_OBJ    "elink_unterminated_obj.h5"
#define FILE_ONE    "elink_unterminated_one.h5"
#define FILE_TARGET "elink_unterminated_target.h5"
#define FILE_COPY   "elink_unterminated_copy.h5"

#define MISSING_FILE "missing-elink-target.h5"
#define MISSING_OBJ  "/missing"

static int g_followed = 0;

static herr_t
block_elink(const char H5_ATTR_UNUSED *parent_file, const char H5_ATTR_UNUSED *parent_group,
            const char H5_ATTR_UNUSED *child_file, const char H5_ATTR_UNUSED *child_obj,
            unsigned H5_ATTR_UNUSED *acc_flags, hid_t H5_ATTR_UNUSED fapl_id, void H5_ATTR_UNUSED *op_data)
{
    g_followed++;
    /* Stop before the library opens a target from these bytes. */
    return -1;
}

static herr_t
note_open_attempt(unsigned n, const H5E_error2_t *err, void *client)
{
    int *seen = (int *)client;

    (void)n;
    if (err == NULL || err->desc == NULL)
        return 0;
    /* These descriptions are reached only after the link value has been
     * used as a C string. A rejection during decode does not emit them. */
    if (strstr(err->desc, "unable to open external file") != NULL || strstr(err->desc, "doesn't exist") != NULL)
        *seen = 1;
    return 0;
}

/* Return 1 when this failure tried to open an external file by the raw value. */
static int
opened_external_file(void)
{
    int seen = 0;

    (void)H5Ewalk2(H5E_DEFAULT, H5E_WALK_DOWNWARD, note_open_attempt, &seen);
    return seen;
}

static hid_t
open_lapl(void)
{
    hid_t lapl;

    lapl = H5Pcreate(H5P_LINK_ACCESS);
    if (lapl < 0)
        return H5I_INVALID_HID;
    if (H5Pset_elink_cb(lapl, block_elink, NULL) < 0) {
        H5Pclose(lapl);
        return H5I_INVALID_HID;
    }
    return lapl;
}

static hid_t
open_ro(const char *filename)
{
    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    return H5Fopen(filename, H5F_ACC_RDONLY, H5P_DEFAULT);
}

static int
fail(const char *msg)
{
    fprintf(stderr, "FAIL: %s\n", msg);
    return 1;
}

/* Valid link: traversal must still run, and must not open the missing target. */
static int
test_valid_link(void)
{
    hid_t        fid  = H5I_INVALID_HID;
    hid_t        lapl = H5I_INVALID_HID;
    hid_t        obj  = H5I_INVALID_HID;
    htri_t       exists;
    H5O_info2_t  info;
    haddr_t      addr = HADDR_UNDEF;
    H5VL_object_t *vol_obj;
    H5F_t         *f;
    H5CX_node_t    api_ctx = {{0}, NULL};
    FILE          *sink    = NULL;
    herr_t         dbg = FAIL;
    hid_t          dst  = H5I_INVALID_HID;
    hid_t          ocpy = H5I_INVALID_HID;
    int            rc   = 1;

    g_followed = 0;
    fid        = open_ro(FILE_VALID);
    if (fid < 0)
        return fail("valid file did not open");
    lapl = open_lapl();
    if (lapl < 0)
        goto done;

    H5E_BEGIN_TRY
    {
        obj = H5Oopen(fid, LINK_PATH, lapl);
    }
    H5E_END_TRY
    if (obj >= 0)
        goto done;
    if (g_followed != 1)
        return fail("valid external link was not traversed by H5Oopen");
    if (opened_external_file())
        return fail("blocking callback still opened an external file");

    H5E_BEGIN_TRY
    {
        exists = H5Oexists_by_name(fid, LINK_PATH, lapl);
    }
    H5E_END_TRY
    if (exists != false)
        return fail("dangling valid external link should not exist");
    if (g_followed != 2)
        return fail("H5Oexists_by_name did not traverse a valid external link");

    /* Object-header debug of the group must print the valid link. */
    if (H5Oget_info_by_name3(fid, GROUP_NAME, &info, H5O_INFO_BASIC, H5P_DEFAULT) < 0)
        return fail("H5Oget_info_by_name3 failed for the valid group");
    if (H5VLnative_token_to_addr(fid, info.token, &addr) < 0)
        return fail("token conversion failed");
    vol_obj = H5VL_vol_object(fid);
    f       = (H5F_t *)H5VL_object_data(vol_obj);
    if (H5CX_push(&api_ctx) < 0)
        return fail("H5CX_push failed");
    if (H5AC_ignore_tags(f) < 0) {
        H5CX_pop(false);
        return fail("H5AC_ignore_tags failed");
    }
    sink = tmpfile();
    if (sink == NULL) {
        H5CX_pop(false);
        return fail("tmpfile failed");
    }
    dbg = H5O_debug(f, addr, sink, 0, 24);
    H5CX_pop(false);
    if (dbg < 0)
        return fail("H5O_debug rejected a valid external link");

    dst = H5Fcreate(FILE_COPY, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (dst < 0)
        return fail("could not create copy destination");
    ocpy = H5Pcreate(H5P_OBJECT_COPY);
    if (ocpy < 0)
        goto done;
    if (H5Pset_copy_object(ocpy, H5O_COPY_EXPAND_EXT_LINK_FLAG) < 0)
        goto done;
    if (H5Ocopy(fid, GROUP_NAME, dst, GROUP_NAME, ocpy, H5P_DEFAULT) < 0)
        return fail("H5Ocopy of a dangling valid external link failed");

    rc = 0;

done:
    if (rc != 0 && g_followed == 0)
        fprintf(stderr, "FAIL: valid-link setup failed\n");
    if (sink)
        fclose(sink);
    if (ocpy >= 0)
        H5Pclose(ocpy);
    if (dst >= 0)
        H5Fclose(dst);
    if (obj >= 0)
        H5Oclose(obj);
    if (lapl >= 0)
        H5Pclose(lapl);
    if (fid >= 0)
        H5Fclose(fid);
    return rc;
}

/* Shared checks for an API that accepts a link-access property list. */
static int
reject_with_lapl(const char *filename, const char *path, int through_link)
{
    hid_t  fid  = H5I_INVALID_HID;
    hid_t  lapl = H5I_INVALID_HID;
    hid_t  obj    = H5I_INVALID_HID;
    htri_t exists = FAIL;
    int    info_ok = 0;
    int    which   = through_link;
    int    rc    = 1;

    g_followed = 0;
    fid        = open_ro(filename);
    if (fid < 0)
        return fail("crafted file did not open");
    lapl = open_lapl();
    if (lapl < 0)
        goto done;

    H5E_BEGIN_TRY
    {
        if (which == 0)
            obj = H5Oopen(fid, path, lapl);
        else if (which == 1)
            exists = H5Oexists_by_name(fid, path, lapl);
        else if (which == 2)
            exists = H5Lexists(fid, path, lapl);
        else if (which == 3) {
            H5O_info2_t info;

            if (H5Oget_info_by_name3(fid, path, &info, H5O_INFO_BASIC, lapl) >= 0)
                info_ok = 1;
        }
        else
            obj = H5Aopen_by_name(fid, path, "attr", H5P_DEFAULT, lapl);
    }
    H5E_END_TRY

    if (g_followed != 0)
        return fail("malformed external link was traversed");
    if (opened_external_file())
        return fail("malformed external link opened an external file");
    if (which == 0 || which == 4) {
        if (obj >= 0)
            return fail("open of a malformed external link succeeded");
    }
    else if (which == 1 || which == 2) {
        if (exists == true)
            return fail("malformed external link reported the target as present");
    }
    else if (info_ok)
        return fail("H5Oget_info_by_name3 followed a malformed external link");

    rc = 0;

done:
    if (obj >= 0 && which != 3)
        H5Oclose(obj);
    if (lapl >= 0)
        H5Pclose(lapl);
    if (fid >= 0)
        H5Fclose(fid);
    return rc;
}

static int
reject_open_without_lapl(const char *filename, int kind)
{
    hid_t fid = H5I_INVALID_HID;
    hid_t obj = H5I_INVALID_HID;
    int   rc  = 1;

    fid = open_ro(filename);
    if (fid < 0)
        return fail("crafted file did not open");

    H5E_BEGIN_TRY
    {
        if (kind == 0)
            obj = H5Dopen2(fid, LINK_PATH, H5P_DEFAULT);
        else if (kind == 1)
            obj = H5Gopen2(fid, LINK_PATH, H5P_DEFAULT);
        else
            obj = H5Topen2(fid, LINK_PATH, H5P_DEFAULT);
    }
    H5E_END_TRY

    if (obj >= 0)
        return fail("typed open of a malformed external link succeeded");
    if (opened_external_file())
        return fail("typed open used the external-link value as a filename");

    rc = 0;

    if (obj >= 0)
        H5Oclose(obj);
    if (fid >= 0)
        H5Fclose(fid);
    return rc;
}

static int
test_bad_h5oopen(void)
{
    return reject_with_lapl(FILE_BAD, LINK_PATH, 0);
}

static int
test_bad_h5oexists(void)
{
    return reject_with_lapl(FILE_BAD, LINK_PATH, 1);
}

static int
test_bad_h5lexists_through(void)
{
    /* The external link is not the last component, so lookup follows it. */
    return reject_with_lapl(FILE_BAD, THROUGH_PATH, 2);
}

static int
test_bad_h5oget_info(void)
{
    return reject_with_lapl(FILE_BAD, LINK_PATH, 3);
}

static int
test_bad_h5aopen(void)
{
    return reject_with_lapl(FILE_BAD, LINK_PATH, 4);
}

static int
test_bad_h5dopen(void)
{
    return reject_open_without_lapl(FILE_BAD, 0);
}

static int
test_bad_h5gopen(void)
{
    return reject_open_without_lapl(FILE_BAD, 1);
}

static int
test_bad_h5topen(void)
{
    return reject_open_without_lapl(FILE_BAD, 2);
}

static int
test_bad_h5ocopy(void)
{
    hid_t fid  = H5I_INVALID_HID;
    hid_t dst  = H5I_INVALID_HID;
    hid_t ocpy = H5I_INVALID_HID;
    herr_t copied = FAIL;
    htri_t exists = false;
    int    rc     = 1;

    fid = open_ro(FILE_BAD);
    if (fid < 0)
        return fail("crafted file did not open");
    dst = H5Fcreate(FILE_COPY, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (dst < 0)
        goto done;
    ocpy = H5Pcreate(H5P_OBJECT_COPY);
    if (ocpy < 0)
        goto done;
    if (H5Pset_copy_object(ocpy, H5O_COPY_EXPAND_EXT_LINK_FLAG) < 0)
        goto done;

    H5E_BEGIN_TRY
    {
        copied = H5Ocopy(fid, GROUP_NAME, dst, GROUP_NAME, ocpy, H5P_DEFAULT);
    }
    H5E_END_TRY
    if (copied >= 0)
        return fail("H5Ocopy expanded a malformed external link");
    if (opened_external_file())
        return fail("H5Ocopy opened an external file from a malformed link");

    H5E_BEGIN_TRY
    {
        exists = H5Lexists(dst, GROUP_NAME, H5P_DEFAULT);
    }
    H5E_END_TRY
    if (exists == true)
        return fail("H5Ocopy created the destination group before rejecting the link");

    rc = 0;

done:
    if (ocpy >= 0)
        H5Pclose(ocpy);
    if (dst >= 0)
        H5Fclose(dst);
    if (fid >= 0)
        H5Fclose(fid);
    return rc;
}

static int
debug_group(const char *filename, int expect_fail)
{
    hid_t          fid  = H5I_INVALID_HID;
    H5O_info2_t    info;
    haddr_t        addr = HADDR_UNDEF;
    H5VL_object_t *vol_obj;
    H5F_t         *f;
    H5CX_node_t    api_ctx = {{0}, NULL};
    FILE          *sink    = NULL;
    herr_t         dbg = FAIL;
    int            rc = 1;

    fid = open_ro(filename);
    if (fid < 0)
        return fail("file did not open for debug");
    if (H5Oget_info_by_name3(fid, GROUP_NAME, &info, H5O_INFO_BASIC, H5P_DEFAULT) < 0) {
        /* Decoder rejection while reading the group is a successful fix. */
        if (expect_fail)
            rc = 0;
        goto done;
    }
    if (H5VLnative_token_to_addr(fid, info.token, &addr) < 0)
        goto done;
    vol_obj = H5VL_vol_object(fid);
    f       = (H5F_t *)H5VL_object_data(vol_obj);
    if (H5CX_push(&api_ctx) < 0)
        goto done;
    if (H5AC_ignore_tags(f) < 0) {
        H5CX_pop(false);
        goto done;
    }
    sink = tmpfile();
    if (sink == NULL) {
        H5CX_pop(false);
        goto done;
    }
    H5E_BEGIN_TRY
    {
        dbg = H5O_debug(f, addr, sink, 0, 24);
    }
    H5E_END_TRY
    H5CX_pop(false);

    if (expect_fail) {
        if (dbg >= 0)
            return fail("H5O_debug printed a malformed external link");
    }
    else if (dbg < 0)
        return fail("H5O_debug failed on a valid external link");

    rc = 0;

done:
    if (sink)
        fclose(sink);
    if (fid >= 0)
        H5Fclose(fid);
    return rc;
}

static int
test_bad_debug(void)
{
    return debug_group(FILE_BAD, 1);
}

static int
test_obj_h5oopen(void)
{
    /* Filename is terminated and names FILE_TARGET. The object name is not. */
    return reject_with_lapl(FILE_OBJ, LINK_PATH, 0);
}

static int
test_obj_h5oexists(void)
{
    return reject_with_lapl(FILE_OBJ, LINK_PATH, 1);
}

static int
test_obj_h5dopen(void)
{
    return reject_open_without_lapl(FILE_OBJ, 0);
}

static int
test_one_h5oopen(void)
{
    /* A single NUL at the end is a filename with no object path. */
    return reject_with_lapl(FILE_ONE, LINK_PATH, 0);
}

static int
test_one_debug(void)
{
    return debug_group(FILE_ONE, 1);
}

static int
run_case(const char *name, int (*fn)(void))
{
    pid_t pid;
    int   status;

    fflush(NULL);
    pid = fork();
    if (pid < 0) {
        fprintf(stderr, "FAIL: %s (fork)\n", name);
        return 1;
    }
    if (pid == 0) {
        int rc = fn();

        fflush(NULL);
        _exit(rc == 0 ? 0 : 1);
    }
    if (waitpid(pid, &status, 0) < 0) {
        fprintf(stderr, "FAIL: %s (wait)\n", name);
        return 1;
    }
    if (WIFSIGNALED(status)) {
        fprintf(stderr, "FAIL: %s (signal %d)\n", name, WTERMSIG(status));
        return 1;
    }
    if (!WIFEXITED(status) || WEXITSTATUS(status) != 0) {
        fprintf(stderr, "FAIL: %s (exit %d)\n", name, WIFEXITED(status) ? WEXITSTATUS(status) : -1);
        return 1;
    }
    printf("PASS: %s\n", name);
    return 0;
}

static int
create_inputs(void)
{
    hid_t   fid = H5I_INVALID_HID;
    hid_t   gid = H5I_INVALID_HID;
    uint8_t bad[16];
    uint8_t obj[128];
    uint8_t one[10];
    size_t  flen;
    size_t  obj_size;
    herr_t  status;

    memset(bad, 'A', sizeof(bad));
    bad[0] = 0; /* version 0, no flags, and no NUL in the rest */

    flen = strlen(FILE_TARGET);
    memset(obj, 'B', sizeof(obj));
    obj[0] = 0;
    memcpy(obj + 1, FILE_TARGET, flen);
    obj[1 + flen] = '\0';
    /* Eight object-name bytes and no terminator inside the stored length. */
    obj_size = 1 + flen + 1 + 8;

    memset(one, 'C', sizeof(one));
    one[0] = 0;
    one[sizeof(one) - 1] = '\0';

    fid = H5Fcreate(FILE_TARGET, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (fid < 0)
        return -1;
    if (H5Fclose(fid) < 0)
        return -1;

    fid = H5Fcreate(FILE_VALID, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (fid < 0)
        return -1;
    gid = H5Gcreate2(fid, GROUP_NAME, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if (gid < 0)
        return -1;
    status = H5Lcreate_external(MISSING_FILE, MISSING_OBJ, gid, LINK_NAME, H5P_DEFAULT, H5P_DEFAULT);
    if (H5Gclose(gid) < 0)
        return -1;
    if (H5Fclose(fid) < 0)
        return -1;
    if (status < 0)
        return -1;

    fid = H5Fcreate(FILE_BAD, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (fid < 0)
        return -1;
    gid = H5Gcreate2(fid, GROUP_NAME, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if (gid < 0)
        return -1;
    status = H5Lcreate_ud(gid, LINK_NAME, H5L_TYPE_EXTERNAL, bad, sizeof(bad), H5P_DEFAULT, H5P_DEFAULT);
    if (H5Gclose(gid) < 0)
        return -1;
    if (H5Fclose(fid) < 0)
        return -1;
    if (status < 0)
        return -1;

    fid = H5Fcreate(FILE_OBJ, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (fid < 0)
        return -1;
    gid = H5Gcreate2(fid, GROUP_NAME, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if (gid < 0)
        return -1;
    status = H5Lcreate_ud(gid, LINK_NAME, H5L_TYPE_EXTERNAL, obj, obj_size, H5P_DEFAULT, H5P_DEFAULT);
    if (H5Gclose(gid) < 0)
        return -1;
    if (H5Fclose(fid) < 0)
        return -1;
    if (status < 0)
        return -1;

    fid = H5Fcreate(FILE_ONE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    if (fid < 0)
        return -1;
    gid = H5Gcreate2(fid, GROUP_NAME, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if (gid < 0)
        return -1;
    status = H5Lcreate_ud(gid, LINK_NAME, H5L_TYPE_EXTERNAL, one, sizeof(one), H5P_DEFAULT, H5P_DEFAULT);
    if (H5Gclose(gid) < 0)
        return -1;
    if (H5Fclose(fid) < 0)
        return -1;
    if (status < 0)
        return -1;

    return 0;
}

int
main(void)
{
    int failed = 0;

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    if (create_inputs() < 0) {
        fprintf(stderr, "FAIL: could not create input files\n");
        H5Eprint2(H5E_DEFAULT, stderr);
        return 1;
    }
    /* Drop library state before forking. */
    H5close();

    failed |= run_case("valid_external_link", test_valid_link);
    failed |= run_case("unterminated_h5oopen", test_bad_h5oopen);
    failed |= run_case("unterminated_h5oexists_by_name", test_bad_h5oexists);
    failed |= run_case("unterminated_h5lexists_through", test_bad_h5lexists_through);
    failed |= run_case("unterminated_h5oget_info_by_name", test_bad_h5oget_info);
    failed |= run_case("unterminated_h5aopen_by_name", test_bad_h5aopen);
    failed |= run_case("unterminated_h5dopen2", test_bad_h5dopen);
    failed |= run_case("unterminated_h5gopen2", test_bad_h5gopen);
    failed |= run_case("unterminated_h5topen2", test_bad_h5topen);
    failed |= run_case("unterminated_h5ocopy_expand", test_bad_h5ocopy);
    failed |= run_case("unterminated_h5o_debug", test_bad_debug);
    failed |= run_case("object_name_unterminated_h5oopen", test_obj_h5oopen);
    failed |= run_case("object_name_unterminated_h5oexists", test_obj_h5oexists);
    failed |= run_case("object_name_unterminated_h5dopen2", test_obj_h5dopen);
    failed |= run_case("single_string_h5oopen", test_one_h5oopen);
    failed |= run_case("single_string_h5o_debug", test_one_debug);

    remove(FILE_VALID);
    remove(FILE_BAD);
    remove(FILE_OBJ);
    remove(FILE_ONE);
    remove(FILE_TARGET);
    remove(FILE_COPY);

    if (failed) {
        fprintf(stderr, "external link value was followed or over-read\n");
        return 1;
    }
    printf("malformed external links were rejected\n");
    return 0;
}
