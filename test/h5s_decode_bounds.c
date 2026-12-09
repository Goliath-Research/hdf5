/*
 * Spec for the dataspace decode bounds checks.
 *
 * H5Sdecode() and H5Pdecode() of a virtual layout both call H5S_decode(),
 * which passes SIZE_MAX into selection decoding and thereby skips the
 * end-of-buffer checks. These tests place a guard page on the first byte
 * the caller did not provide.
 *
 * While the bug is present, a truncated point or hyperslab selection dies
 * with SIGSEGV (or H5Sdecode/H5Pdecode accepts the buffer). After the
 * remaining length is enforced, each truncated buffer is rejected and the
 * guard page is not touched. A complete one-point buffer still decodes.
 *
 * A point count whose native-width product wraps a 64-bit size_t
 * (2^61 elements, 8-byte encoded coordinates, rank 1) must be rejected
 * before any coordinate is read. A 2-byte encoding cannot carry that count:
 * the count field is the same width as each coordinate.
 *
 * Not covered here:
 *   fortran/src/H5Sf.c h5sdecode_c calls H5Sdecode() with no character
 *   length, so it is the same entry point as the point-short case. This
 *   build does not compile the Fortran wrapper.
 *   src/H5Dmpio.c decodes parallel filtered-chunk messages with H5S_decode().
 *   Reaching it needs an MPI job; it is the same decoder.
 *   H5S__all_deserialize and H5S__none_deserialize advance 8 bytes with
 *   pointer arithmetic and do not load those bytes. all-truncated and
 *   none-truncated still require a clean rejection once a length is known.
 */

#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>

#include "hdf5.h"

static void
put_u16(unsigned char *p, uint16_t v)
{
    p[0] = (unsigned char)(v & 0xff);
    p[1] = (unsigned char)((v >> 8) & 0xff);
}

static void
put_u32(unsigned char *p, uint32_t v)
{
    p[0] = (unsigned char)(v & 0xff);
    p[1] = (unsigned char)((v >> 8) & 0xff);
    p[2] = (unsigned char)((v >> 16) & 0xff);
    p[3] = (unsigned char)((v >> 24) & 0xff);
}

static void
put_u64(unsigned char *p, uint64_t v)
{
    int i;

    for (i = 0; i < 8; i++) {
        p[i] = (unsigned char)(v & 0xff);
        v >>= 8;
    }
}

/* Rank-1 simple extent, version 2, dimension 100, no maximum. 12 bytes. */
static size_t
write_extent(unsigned char *p)
{
    p[0] = 2;
    p[1] = 1;
    p[2] = 0;
    p[3] = 1; /* H5S_SIMPLE */
    put_u64(p + 4, 100);
    return 12;
}

static size_t
write_prefix(unsigned char *p, size_t extent_size)
{
    p[0] = 0x01; /* H5O_SDSPACE_ID */
    p[1] = 0x00; /* H5S_ENCODE_VERSION */
    p[2] = 0x08; /* sizeof_size */
    put_u32(p + 3, (uint32_t)extent_size);
    return 7;
}

static size_t
build_point(unsigned char *p, uint8_t enc, uint64_t count, int with_coord)
{
    size_t        n = 0;
    unsigned char extent[16];
    size_t        extent_size = write_extent(extent);

    n += write_prefix(p + n, extent_size);
    memcpy(p + n, extent, extent_size);
    n += extent_size;

    put_u32(p + n, 1); /* H5S_SEL_POINTS */
    n += 4;
    put_u32(p + n, 2); /* H5S_POINT_VERSION_2 */
    n += 4;
    p[n++] = enc;
    put_u32(p + n, 1); /* rank */
    n += 4;
    if (enc == 2)
        put_u16(p + n, (uint16_t)count);
    else if (enc == 8)
        put_u64(p + n, count);
    else
        return 0;
    n += enc;
    if (with_coord) {
        if (enc == 2)
            put_u16(p + n, 0);
        else
            put_u64(p + n, 0);
        n += enc;
    }
    return n;
}

/* Irregular (flags 0) or regular (flags 1) hyperslab, version 3, 2-byte info.
 * The block or start/stride/count/block bytes are omitted on purpose. */
static size_t
build_hyper(unsigned char *p, int regular, uint16_t nblocks)
{
    size_t        n = 0;
    unsigned char extent[16];
    size_t        extent_size = write_extent(extent);

    n += write_prefix(p + n, extent_size);
    memcpy(p + n, extent, extent_size);
    n += extent_size;

    put_u32(p + n, 2); /* H5S_SEL_HYPERSLABS */
    n += 4;
    put_u32(p + n, 3); /* H5S_HYPER_VERSION_3 */
    n += 4;
    p[n++] = (unsigned char)(regular ? 0x01 : 0x00);
    p[n++] = 2;
    put_u32(p + n, 1);
    n += 4;
    if (!regular) {
        put_u16(p + n, nblocks);
        n += 2;
    }
    return n;
}

static size_t
build_sel_header_only(unsigned char *p, uint32_t sel_type, uint32_t version)
{
    size_t        n = 0;
    unsigned char extent[16];
    size_t        extent_size = write_extent(extent);

    n += write_prefix(p + n, extent_size);
    memcpy(p + n, extent, extent_size);
    n += extent_size;
    put_u32(p + n, sel_type);
    n += 4;
    put_u32(p + n, version);
    n += 4;
    return n;
}

/* expect_reject: truncated input must return an error.
 * Otherwise the buffer is complete and decode must succeed without
 * touching the guard page. */
static int
decode_guarded(const unsigned char *payload, size_t len, const char *name, int property_list,
               int expect_reject)
{
    long           page = sysconf(_SC_PAGESIZE);
    void          *region;
    unsigned char *buf;
    hid_t          id;

    if (len == 0 || len > (size_t)page) {
        fprintf(stderr, "%s: bad payload length %zu\n", name, len);
        return 2;
    }

    region = mmap(NULL, (size_t)page * 2, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (region == MAP_FAILED) {
        perror("mmap");
        return 2;
    }
    if (mprotect((unsigned char *)region + page, (size_t)page, PROT_NONE) != 0) {
        perror("mprotect");
        return 2;
    }

    buf = (unsigned char *)region + page - (long)len;
    memcpy(buf, payload, len);

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    id = property_list ? H5Pdecode(buf) : H5Sdecode(buf);
    if (expect_reject) {
        if (id >= 0) {
            fprintf(stderr, "%s: decode accepted a buffer that does not hold the claimed bytes\n", name);
            if (property_list)
                H5Pclose(id);
            else
                H5Sclose(id);
            munmap(region, (size_t)page * 2);
            return 1;
        }
        printf("%s: rejected without reading past the buffer\n", name);
    }
    else if (id < 0) {
        fprintf(stderr, "%s: decode rejected a complete buffer\n", name);
        munmap(region, (size_t)page * 2);
        return 1;
    }
    else {
        if (property_list)
            H5Pclose(id);
        else
            H5Sclose(id);
        printf("%s: decoded without reading past the buffer\n", name);
    }
    munmap(region, (size_t)page * 2);
    return 0;
}

static int
run_child(int (*fn)(void))
{
    pid_t pid = fork();
    int   st;

    if (pid < 0) {
        perror("fork");
        return 2;
    }
    if (pid == 0) {
        int rc = fn();
        fflush(stdout);
        fflush(stderr);
        _exit(rc);
    }
    if (waitpid(pid, &st, 0) < 0) {
        perror("waitpid");
        return 2;
    }
    if (WIFSIGNALED(st)) {
        fprintf(stderr, "child died with signal %d\n", WTERMSIG(st));
        return 1;
    }
    if (!WIFEXITED(st))
        return 1;
    return WEXITSTATUS(st);
}

static int
case_point_short(void)
{
    unsigned char payload[128];
    size_t        len = build_point(payload, 2, 8, 0);

    return decode_guarded(payload, len, "point-short", 0, 1);
}

static int
case_point_encoded_short(void)
{
    hsize_t        dim   = 100;
    hsize_t        coord = 0;
    hid_t          sid, fapl;
    size_t         n = 0;
    unsigned char *buf;
    herr_t         st;
    size_t         len;

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    fapl = H5Pcreate(H5P_FILE_ACCESS);
    if (fapl < 0 || H5Pset_libver_bounds(fapl, H5F_LIBVER_V112, H5F_LIBVER_LATEST) < 0)
        return 2;
    sid = H5Screate_simple(1, &dim, NULL);
    if (sid < 0 || H5Sselect_elements(sid, H5S_SELECT_SET, 1, &coord) < 0)
        return 2;
    st = H5Sencode2(sid, NULL, &n, fapl);
    if (st < 0 || n < 4)
        return 2;
    buf = calloc(1, n);
    if (!buf)
        return 2;
    st = H5Sencode2(sid, buf, &n, fapl);
    H5Sclose(sid);
    H5Pclose(fapl);
    if (st < 0)
        return 2;

    /* enc size, rank, 2-byte count, one 2-byte coordinate. */
    if (n < 9 || buf[n - 9] != 2 || buf[n - 8] != 1 || buf[n - 7] != 0 || buf[n - 6] != 0 || buf[n - 5] != 0 ||
        buf[n - 4] != 1 || buf[n - 3] != 0) {
        fprintf(stderr, "point-encoded-short: unexpected encoding\n");
        free(buf);
        return 2;
    }
    buf[n - 4] = 8; /* count was 1 */
    buf[n - 3] = 0;
    len        = n - 2; /* drop the single coordinate */
    st         = (herr_t)decode_guarded(buf, len, "point-encoded-short", 0, 1);
    free(buf);
    return (int)st;
}

static int
case_point_empty(void)
{
    unsigned char payload[128];
    size_t        len = build_point(payload, 2, 0, 0);

    /* No coordinate bytes follow a zero count. The next byte must not be read. */
    return decode_guarded(payload, len, "point-empty", 0, 0);
}

static int
case_point_valid(void)
{
    unsigned char payload[128];
    size_t        len = build_point(payload, 2, 1, 1);
    hid_t         id;
    hssize_t      n;

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    id = H5Sdecode(payload);
    if (id < 0) {
        fprintf(stderr, "point-valid: H5Sdecode rejected a complete one-point buffer (%zu bytes)\n", len);
        return 1;
    }
    n = H5Sget_select_npoints(id);
    H5Sclose(id);
    if (n != 1) {
        fprintf(stderr, "point-valid: expected 1 point, got %lld\n", (long long)n);
        return 1;
    }
    printf("point-valid: decoded one point\n");
    return decode_guarded(payload, len, "point-valid-guarded", 0, 0);
}

static int
case_point_wrap64(void)
{
    unsigned char payload[128];
    /* 2^61 * sizeof(hsize_t) wraps size_t. The encoded element width is also 8. */
    size_t len = build_point(payload, 8, (uint64_t)1 << 61, 0);

    return decode_guarded(payload, len, "point-wrap64", 0, 1);
}

static int
case_hyper_short(void)
{
    unsigned char payload[128];
    size_t        len = build_hyper(payload, 0, 4);

    return decode_guarded(payload, len, "hyper-short", 0, 1);
}

static int
case_hyper_regular_short(void)
{
    unsigned char payload[128];
    size_t        len = build_hyper(payload, 1, 0);

    return decode_guarded(payload, len, "hyper-regular-short", 0, 1);
}

static int
case_all_truncated(void)
{
    unsigned char payload[128];
    size_t        len = build_sel_header_only(payload, 3, 1); /* H5S_SEL_ALL, version 1 */

    return decode_guarded(payload, len, "all-truncated", 0, 1);
}

static int
case_none_truncated(void)
{
    unsigned char payload[128];
    size_t        len = build_sel_header_only(payload, 0, 1); /* H5S_SEL_NONE, version 1 */

    return decode_guarded(payload, len, "none-truncated", 0, 1);
}

/* Patch the first embedded dataspace in an encoded virtual DCPL so its
 * selection is a point list whose coordinates are not in the buffer. */
static int
case_dcpl_short(void)
{
    hsize_t        dim = 100;
    hid_t          dcpl, vspace, src, fapl;
    size_t         n = 0;
    unsigned char *buf;
    unsigned char *found;
    size_t         sel;
    unsigned char  point_hdr[64];
    size_t         hdr_len;
    int            rc;

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    fapl = H5Pcreate(H5P_FILE_ACCESS);
    if (fapl < 0 || H5Pset_libver_bounds(fapl, H5F_LIBVER_V112, H5F_LIBVER_LATEST) < 0)
        return 2;
    dcpl   = H5Pcreate(H5P_DATASET_CREATE);
    vspace = H5Screate_simple(1, &dim, NULL);
    src    = H5Screate_simple(1, &dim, NULL);
    if (dcpl < 0 || vspace < 0 || src < 0)
        return 2;
    if (H5Pset_virtual(dcpl, vspace, "src.h5", "/dset", src) < 0)
        return 2;
    if (H5Pencode2(dcpl, NULL, &n, fapl) < 0 || n < 64)
        return 2;
    buf = calloc(1, n);
    if (!buf)
        return 2;
    if (H5Pencode2(dcpl, buf, &n, fapl) < 0) {
        free(buf);
        return 2;
    }
    H5Pclose(dcpl);
    H5Sclose(vspace);
    H5Sclose(src);
    H5Pclose(fapl);

    found = NULL;
    {
        size_t i;
        const unsigned char sig[7] = {0x01, 0x00, 0x08, 0x18, 0x00, 0x00, 0x00};

        for (i = 0; i + 7 + 24 + 16 <= n; i++) {
            if (memcmp(buf + i, sig, 7) == 0) {
                found = buf + i;
                break;
            }
        }
    }
    if (!found) {
        fprintf(stderr, "dcpl-short: encoded layout has no dataspace blob\n");
        free(buf);
        return 2;
    }
    sel = (size_t)(found - buf) + 7 + 24;
    if (buf[sel] != 3) { /* H5S_SEL_ALL */
        fprintf(stderr, "dcpl-short: expected an all-selection, got %u\n", buf[sel]);
        free(buf);
        return 2;
    }

    hdr_len = build_point(point_hdr, 2, 8, 0);
    /* build_point includes the extent prefix. Keep only the 15-byte selection. */
    if (hdr_len < 15)
        return 2;
    memcpy(buf + sel, point_hdr + (hdr_len - 15), 15);
    rc = decode_guarded(buf, sel + 15, "dcpl-short", 1, 1);
    free(buf);
    return rc;
}

static int
case_dcpl_valid(void)
{
    hsize_t        dim = 100;
    hid_t          dcpl, vspace, src, fapl, decoded;
    size_t         n = 0;
    unsigned char *buf;

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    fapl = H5Pcreate(H5P_FILE_ACCESS);
    if (fapl < 0 || H5Pset_libver_bounds(fapl, H5F_LIBVER_V112, H5F_LIBVER_LATEST) < 0)
        return 2;
    dcpl   = H5Pcreate(H5P_DATASET_CREATE);
    vspace = H5Screate_simple(1, &dim, NULL);
    src    = H5Screate_simple(1, &dim, NULL);
    if (dcpl < 0 || vspace < 0 || src < 0 || H5Pset_virtual(dcpl, vspace, "src.h5", "/dset", src) < 0)
        return 2;
    if (H5Pencode2(dcpl, NULL, &n, fapl) < 0)
        return 2;
    buf = calloc(1, n);
    if (!buf || H5Pencode2(dcpl, buf, &n, fapl) < 0)
        return 2;
    decoded = H5Pdecode(buf);
    free(buf);
    H5Pclose(dcpl);
    H5Sclose(vspace);
    H5Sclose(src);
    H5Pclose(fapl);
    if (decoded < 0) {
        fprintf(stderr, "dcpl-valid: H5Pdecode rejected a complete virtual layout\n");
        return 1;
    }
    H5Pclose(decoded);
    printf("dcpl-valid: decoded virtual layout\n");
    return 0;
}

int
main(int argc, char **argv)
{
    const char *which;
    int         rc = 0;

    if (argc != 2) {
        fprintf(stderr, "usage: %s <case|all>\n", argv[0]);
        return 2;
    }
    which = argv[1];

    if (strcmp(which, "point-valid") == 0)
        return run_child(case_point_valid);
    if (strcmp(which, "point-empty") == 0)
        return run_child(case_point_empty);
    if (strcmp(which, "point-short") == 0)
        return run_child(case_point_short);
    if (strcmp(which, "point-encoded-short") == 0)
        return run_child(case_point_encoded_short);
    if (strcmp(which, "point-wrap64") == 0)
        return run_child(case_point_wrap64);
    if (strcmp(which, "hyper-short") == 0)
        return run_child(case_hyper_short);
    if (strcmp(which, "hyper-regular-short") == 0)
        return run_child(case_hyper_regular_short);
    if (strcmp(which, "all-truncated") == 0)
        return run_child(case_all_truncated);
    if (strcmp(which, "none-truncated") == 0)
        return run_child(case_none_truncated);
    if (strcmp(which, "dcpl-valid") == 0)
        return run_child(case_dcpl_valid);
    if (strcmp(which, "dcpl-short") == 0)
        return run_child(case_dcpl_short);
    if (strcmp(which, "all") == 0) {
        rc |= run_child(case_point_valid);
        rc |= run_child(case_point_empty);
        rc |= run_child(case_point_wrap64);
        rc |= run_child(case_dcpl_valid);
        rc |= run_child(case_point_short);
        rc |= run_child(case_point_encoded_short);
        rc |= run_child(case_hyper_short);
        rc |= run_child(case_hyper_regular_short);
        rc |= run_child(case_all_truncated);
        rc |= run_child(case_none_truncated);
        rc |= run_child(case_dcpl_short);
        return rc == 0 ? 0 : 1;
    }
    fprintf(stderr, "unknown case %s\n", which);
    return 2;
}
