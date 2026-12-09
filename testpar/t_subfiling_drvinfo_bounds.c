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
 * Bounds checks for the subfiling superblock driver-info decoder.
 *
 * H5FD__subfiling_sb_decode() is invoked from H5Fopen() with the driver-info
 * bytes and no length (H5FD_sb_load() -> H5FD__sb_decode()). These tests open
 * a real subfiling file whose driver-info message has been rewritten, and
 * require H5Fopen() to fail without reading or allocating past that message.
 *
 * Build libhdf5 and this file with -fsanitize=address. A one-byte over-read
 * must abort the process; exit status 0 means the open was rejected first.
 *
 * Modes:
 *   control      unmodified file opens
 *   roundtrip    an in-bounds config-file prefix still opens
 *   prefix       prefix length does not fit in the message (must not allocate
 *                or copy that many bytes)
 *   short        message shorter than the 36-byte fixed header
 *   nested       prefix length fits, nested IOC driver info does not
 *
 * The same decoder is also reached from the legacy driver-info block
 * (H5F__cache_drvrinfo_deserialize in src/H5Fsuper_cache.c). That entry point
 * is not given its own file here: the length has to be enforced inside the
 * subfiling decoder, which both callers use.
 */

#include <mpi.h>

#include <dirent.h>
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#include "hdf5.h"
#include "H5FDsubfiling.h"

#if defined(__has_feature)
#if __has_feature(address_sanitizer)
#define SUBFILING_BOUNDS_ASAN 1
#endif
#endif
#if defined(__SANITIZE_ADDRESS__)
#define SUBFILING_BOUNDS_ASAN 1
#endif
#ifndef SUBFILING_BOUNDS_ASAN
#error "Build this test and libhdf5 with -fsanitize=address so over-reads fail the test"
#endif

/* H5O_HDR_* flags from H5Opublic.h. Chunk size field width is 1 << (flags & 0x03). */
#define OHDR_CHUNK0_SIZE_MASK 0x03u
#define OHDR_STORE_PHASE      0x10u
#define OHDR_STORE_TIMES      0x20u
#define OHDR_ALL_FLAGS        0x3fu

#define SUBFILING_MAGIC           0xFED01331u
#define SUBFILING_FIXED_HEADER    36u
#define SUBFILING_PREFIX_OFFSET   28u
#define FORBIDDEN_PREFIX_LENGTH   261937u

extern uint32_t H5_checksum_metadata(const void *data, size_t len, uint32_t initval);

static size_t  g_forbidden_alloc = 0;
static int     g_watch_alloc     = 0;
static int     g_forbidden_hit   = 0;

static void
alloc_hook(const volatile void *ptr, size_t size)
{
    (void)ptr;
    if (g_watch_alloc && g_forbidden_alloc != 0 && size == g_forbidden_alloc)
        g_forbidden_hit = 1;
}

static void
free_hook(const volatile void *ptr)
{
    (void)ptr;
}

/* Both hooks must be non-NULL or libasan ignores the pair. */
extern void __sanitizer_install_malloc_and_free_hooks(void (*malloc_hook)(const volatile void *, size_t),
                                                      void (*free_hook)(const volatile void *));

static void
die_setup(const char *what)
{
    fprintf(stderr, "setup failed: %s\n", what);
    H5Eprint2(H5E_DEFAULT, stderr);
    exit(2);
}

static uint64_t
load_le(const uint8_t *p, size_t n)
{
    uint64_t v = 0;

    for (size_t i = 0; i < n; i++)
        v |= (uint64_t)p[i] << (8 * i);
    return v;
}

static void
store_le(uint8_t *p, size_t n, uint64_t v)
{
    for (size_t i = 0; i < n; i++)
        p[i] = (uint8_t)((v >> (8 * i)) & 0xff);
}

/* Object header v2 chunk that contains `inside`, checksum included in *end. */
static int
find_ohdr_chunk(const uint8_t *buf, size_t len, size_t inside, size_t *begin, size_t *end)
{
    size_t i = inside;

    for (;;) {
        if (i + 6 <= len && memcmp(buf + i, "OHDR", 4) == 0) {
            uint8_t version = buf[i + 4];
            uint8_t flags   = buf[i + 5];
            size_t  pos     = i + 6;

            if (version == 2 && (flags & ~OHDR_ALL_FLAGS) == 0) {
                int      ok       = 1;
                unsigned sz_bytes = 1u << (flags & OHDR_CHUNK0_SIZE_MASK);

                if (flags & OHDR_STORE_TIMES) {
                    if (pos + 16 > len)
                        ok = 0;
                    else
                        pos += 16;
                }
                if (ok && (flags & OHDR_STORE_PHASE)) {
                    if (pos + 4 > len)
                        ok = 0;
                    else
                        pos += 4;
                }
                if (ok && pos + sz_bytes <= len) {
                    uint64_t chunk0          = load_le(buf + pos, sz_bytes);
                    size_t   prefix_with_sum = (pos + sz_bytes - i) + 4;
                    size_t   total;

                    if (chunk0 <= len && prefix_with_sum <= len - i) {
                        total = (size_t)chunk0 + prefix_with_sum;
                        if (i + total <= len && inside >= i && inside < i + total && total > 4) {
                            uint32_t stored = (uint32_t)load_le(buf + i + total - 4, 4);
                            uint32_t got    = H5_checksum_metadata(buf + i, total - 4, 0);

                            if (stored == got) {
                                *begin = i;
                                *end   = i + total;
                                return 0;
                            }
                        }
                    }
                }
            }
        }
        if (i == 0)
            break;
        i--;
    }
    return -1;
}

static int
find_driver_info(const uint8_t *buf, size_t len, size_t *name_at, size_t *chunk_begin, size_t *chunk_end)
{
    for (size_t i = 0; i + 8 + 2 + SUBFILING_FIXED_HEADER <= len; i++) {
        uint32_t magic;

        if (memcmp(buf + i, "Subfilin", 8) != 0)
            continue;
        magic = (uint32_t)load_le(buf + i + 10, 4);
        if (magic != SUBFILING_MAGIC)
            continue;
        if (find_ohdr_chunk(buf, len, i, chunk_begin, chunk_end) < 0)
            continue;
        *name_at = i;
        return 0;
    }
    return -1;
}

static void
rewrite_checksum(uint8_t *buf, size_t begin, size_t end)
{
    uint32_t sum = H5_checksum_metadata(buf + begin, end - begin - 4, 0);

    store_le(buf + end - 4, 4, sum);
}

static int
load_file(const char *path, uint8_t **out, size_t *out_len)
{
    FILE  *fp = fopen(path, "rb");
    long   sz;
    uint8_t *buf;

    if (!fp)
        return -1;
    if (fseek(fp, 0, SEEK_END) != 0) {
        fclose(fp);
        return -1;
    }
    sz = ftell(fp);
    if (sz < 0) {
        fclose(fp);
        return -1;
    }
    if (fseek(fp, 0, SEEK_SET) != 0) {
        fclose(fp);
        return -1;
    }
    buf = malloc((size_t)sz);
    if (!buf) {
        fclose(fp);
        return -1;
    }
    if (fread(buf, 1, (size_t)sz, fp) != (size_t)sz) {
        free(buf);
        fclose(fp);
        return -1;
    }
    fclose(fp);
    *out     = buf;
    *out_len = (size_t)sz;
    return 0;
}

/* Rewrite the same inode so subfile names, which embed st_ino, stay valid. */
static int
store_file(const char *path, const uint8_t *buf, size_t len)
{
    FILE *fp = fopen(path, "rb+");

    if (!fp)
        return -1;
    if (fwrite(buf, 1, len, fp) != len) {
        fclose(fp);
        return -1;
    }
    if (fclose(fp) != 0)
        return -1;
    return 0;
}

static hid_t
make_fapl(void)
{
    hid_t fapl = H5Pcreate(H5P_FILE_ACCESS);

    if (fapl < 0)
        die_setup("H5Pcreate");
    if (H5Pset_mpi_params(fapl, MPI_COMM_WORLD, MPI_INFO_NULL) < 0)
        die_setup("H5Pset_mpi_params");
    if (H5Pset_fapl_subfiling(fapl, NULL) < 0)
        die_setup("H5Pset_fapl_subfiling");
    return fapl;
}

static void
create_file(const char *path)
{
    hid_t fapl = make_fapl();
    hid_t fid  = H5Fcreate(path, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);

    if (fid < 0)
        die_setup("H5Fcreate");
    if (H5Fclose(fid) < 0)
        die_setup("H5Fclose after create");
    if (H5Pclose(fapl) < 0)
        die_setup("H5Pclose after create");
}

/*
 * Patch one file's driver-info message.
 *   prefix_len == UINT64_MAX leaves the prefix length alone.
 *   payload_len == 0 leaves the uint16 payload length alone.
 * Returns 1 if this file contained the message, 0 if it did not.
 */
static int
patch_one_file(const char *path, uint64_t prefix_len, unsigned payload_len)
{
    uint8_t *buf = NULL;
    size_t   len = 0;
    size_t   name_at, begin, end;
    uint8_t *payload;
    unsigned old_len;
    uint64_t old_prefix;

    if (load_file(path, &buf, &len) < 0)
        die_setup("reading file");
    if (find_driver_info(buf, len, &name_at, &begin, &end) < 0) {
        free(buf);
        return 0;
    }

    old_len = (unsigned)load_le(buf + name_at + 8, 2);
    payload = buf + name_at + 10;
    if (old_len < SUBFILING_FIXED_HEADER || name_at + 10 + old_len > len)
        die_setup("driver-info payload is shorter than the fixed header");
    old_prefix = load_le(payload + SUBFILING_PREFIX_OFFSET, 8);
    if (old_prefix != 0)
        die_setup("expected a zero config-file prefix in the created file");

    if (payload_len != 0) {
        if (payload_len > old_len)
            die_setup("refusing to grow the driver-info payload");
        store_le(buf + name_at + 8, 2, payload_len);
    }
    if (prefix_len != UINT64_MAX)
        store_le(payload + SUBFILING_PREFIX_OFFSET, 8, prefix_len);

    rewrite_checksum(buf, begin, end);
    if (store_file(path, buf, len) < 0)
        die_setup("writing file");
    free(buf);
    return 1;
}

/*
 * Metadata reads go to the subfile. Superblock writes are also mirrored to
 * the stub, so both copies have to carry the same driver-info bytes.
 */
static void
patch_driver_info(const char *dir, uint64_t prefix_len, unsigned payload_len)
{
    DIR           *dp = opendir(dir);
    struct dirent *ent;
    int            patched = 0;

    if (!dp)
        die_setup("opendir");
    while ((ent = readdir(dp)) != NULL) {
        char        path[768];
        struct stat st;

        if (ent->d_name[0] == '.')
            continue;
        snprintf(path, sizeof(path), "%s/%s", dir, ent->d_name);
        if (stat(path, &st) != 0 || !S_ISREG(st.st_mode))
            continue;
        patched += patch_one_file(path, prefix_len, payload_len);
    }
    closedir(dp);
    if (patched < 2)
        die_setup("driver-info message was not in both the stub and the subfile");
}

static int
open_file(const char *path, int watch_prefix_alloc)
{
    hid_t fapl;
    hid_t fid;

    g_forbidden_hit  = 0;
    g_forbidden_alloc = watch_prefix_alloc ? FORBIDDEN_PREFIX_LENGTH : 0;
    g_watch_alloc    = watch_prefix_alloc;

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);
    fapl = make_fapl();
    fid  = H5Fopen(path, H5F_ACC_RDONLY, fapl);
    g_watch_alloc = 0;

    if (fid >= 0) {
        H5Fclose(fid);
        H5Pclose(fapl);
        fprintf(stderr, "H5Fopen succeeded for %s\n", path);
        return 1;
    }
    H5Pclose(fapl);
    if (g_forbidden_hit) {
        fprintf(stderr, "allocated the unchecked prefix (%u bytes) before rejecting the file\n",
                FORBIDDEN_PREFIX_LENGTH);
        return 1;
    }
    return 0;
}

static int
expect_open(const char *path)
{
    hid_t fapl = make_fapl();
    hid_t fid  = H5Fopen(path, H5F_ACC_RDONLY, fapl);

    if (fid < 0) {
        H5Eprint2(H5E_DEFAULT, stderr);
        H5Pclose(fapl);
        fprintf(stderr, "H5Fopen failed for %s\n", path);
        return 1;
    }
    if (H5Fclose(fid) < 0 || H5Pclose(fapl) < 0) {
        fprintf(stderr, "close failed for %s\n", path);
        return 1;
    }
    return 0;
}

int
main(int argc, char **argv)
{
    const char *mode;
    char        dir[] = "/tmp/subf-bounds-XXXXXX";
    char        path[512];
    int         provided = 0;
    int         rc;

    if (argc != 2) {
        fprintf(stderr, "usage: %s control|roundtrip|prefix|short|nested\n", argv[0]);
        return 2;
    }
    mode = argv[1];

    unsetenv("H5FD_SUBFILING_CONFIG_FILE_PREFIX");
    unsetenv("H5FD_SUBFILING_STRIPE_SIZE");
    unsetenv("H5FD_SUBFILING_SUBFILE_PREFIX");
    unsetenv("H5FD_SUBFILING_IOC_PER_NODE");
    unsetenv("H5FD_SUBFILING_IOC_SELECTION_CRITERIA");

    if (MPI_Init_thread(&argc, &argv, MPI_THREAD_MULTIPLE, &provided) != MPI_SUCCESS) {
        fprintf(stderr, "MPI_Init_thread failed\n");
        return 2;
    }
    if (provided != MPI_THREAD_MULTIPLE) {
        fprintf(stderr, "MPI_THREAD_MULTIPLE is required\n");
        MPI_Finalize();
        return 2;
    }

    __sanitizer_install_malloc_and_free_hooks(alloc_hook, free_hook);

    if (!mkdtemp(dir)) {
        perror("mkdtemp");
        MPI_Finalize();
        return 2;
    }
    snprintf(path, sizeof(path), "%s/bounds.h5", dir);

    if (strcmp(mode, "roundtrip") == 0) {
        if (setenv("H5FD_SUBFILING_CONFIG_FILE_PREFIX", dir, 1) != 0)
            die_setup("setenv prefix");
    }

    create_file(path);

    if (strcmp(mode, "roundtrip") == 0)
        unsetenv("H5FD_SUBFILING_CONFIG_FILE_PREFIX");

    if (strcmp(mode, "control") == 0 || strcmp(mode, "roundtrip") == 0) {
        rc = expect_open(path);
    }
    else if (strcmp(mode, "prefix") == 0) {
        /* 36-byte header stays; the uint64 prefix length does not fit in it. */
        patch_driver_info(dir, FORBIDDEN_PREFIX_LENGTH, 0);
        rc = open_file(path, 1);
    }
    else if (strcmp(mode, "short") == 0) {
        /* One byte short of the fixed header. Reads of that header must not run. */
        patch_driver_info(dir, UINT64_MAX, SUBFILING_FIXED_HEADER - 1);
        rc = open_file(path, 0);
    }
    else if (strcmp(mode, "nested") == 0) {
        /*
         * Prefix length 0 fits in the 36-byte payload. The nested IOC name and
         * driver info, which the decoder consumes next, do not.
         */
        patch_driver_info(dir, UINT64_MAX, SUBFILING_FIXED_HEADER);
        rc = open_file(path, 0);
    }
    else {
        fprintf(stderr, "unknown mode %s\n", mode);
        rc = 2;
    }

    MPI_Finalize();
    return rc;
}
