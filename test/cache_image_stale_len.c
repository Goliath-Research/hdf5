/*
 * This file is part of the verification for a metadata-cache-image load bug.
 *
 * Opening an ordinary file whose superblock extension points at a cache image
 * loads that image on the next metadata protect, and again on close if no
 * protect has loaded it yet. After the image header is consumed, entry
 * reconstruction is still given the original block length. The entry-size
 * check therefore accepts a size that extends past the allocated image
 * buffer, and the following copy reads those bytes.
 *
 * Build and run this file with AddressSanitizer (see the header comment in
 * the test's main). The crafted file must be rejected with an HDF5 error and
 * must not read past the image allocation. A fix that still performs that
 * read, including one that re-derives the same stale end pointer before
 * copying, fails this process under AddressSanitizer.
 *
 * The on-disk constants below are the values stored in a cache-image block.
 * They match H5AC_OHDR_ID and H5C_RING_USER in the library sources.
 */
/* Clang exposes this as a feature; GCC defines __SANITIZE_ADDRESS__. */
#if defined(__has_feature)
#if __has_feature(address_sanitizer)
#define CACHE_IMAGE_TEST_ASAN 1
#endif
#endif
#if defined(__SANITIZE_ADDRESS__)
#define CACHE_IMAGE_TEST_ASAN 1
#endif
#ifndef CACHE_IMAGE_TEST_ASAN
#error "Build this test with -fsanitize=address so an out-of-bounds image copy fails the run"
#endif

#include "hdf5.h"

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Object-header cache type id (H5AC_OHDR_ID). */
#define MDCI_TYPE_OHDR 5
/* Default metadata ring (H5C_RING_USER). */
#define MDCI_RING_USER 1

#define SIG_LEN 8
static const unsigned char HDF5_SIG[SIG_LEN] = {0x89, 'H', 'D', 'F', '\r', '\n', 0x1a, '\n'};
static const unsigned char MDCI_SIG[4]       = {'M', 'D', 'C', 'I'};

static void
die(const char *msg)
{
    fprintf(stderr, "setup failure: %s\n", msg);
    exit(2);
}

/* HDF5 file metadata is little-endian. See H5encode.h. */
static uint64_t
load_le(const unsigned char *p, unsigned width)
{
    uint64_t value = 0;
    unsigned i;

    for (i = 0; i < width; i++)
        value |= ((uint64_t)p[i]) << (8 * i);
    return value;
}

static void
store_le(unsigned char *p, unsigned width, uint64_t value)
{
    unsigned i;

    for (i = 0; i < width; i++) {
        p[i] = (unsigned char)(value & 0xff);
        value >>= 8;
    }
}

/*
 * Rewrite the first cache-image entry so its size is exactly the largest
 * value the stale remaining-length check accepts. With 8-byte file sizes
 * that copy extends 17 bytes past the image allocation.
 *
 * Returns 0 on success. On success, *entry_size_out is the patched size and
 * *overread_out is how many bytes past the allocation that size reaches.
 */
static int
patch_cache_image(unsigned char *buf, size_t len, uint64_t *entry_size_out, unsigned *overread_out)
{
    unsigned        sizeof_addr;
    unsigned        sizeof_size;
    unsigned        version;
    size_t          header_size;
    size_t          entry_header;
    size_t          off;
    size_t          i;
    uint64_t        image_data_len;
    uint32_t        num_entries;
    uint64_t        entry_size;

    if (len < SIG_LEN + 4 || memcmp(buf, HDF5_SIG, SIG_LEN) != 0)
        return -1;

    version = buf[SIG_LEN];
    if (version >= 2) {
        sizeof_addr = buf[SIG_LEN + 1];
        sizeof_size = buf[SIG_LEN + 2];
    }
    else if (len >= 16) {
        /* v0/v1: sizes sit four bytes after the version byte. */
        sizeof_addr = buf[SIG_LEN + 1 + 4];
        sizeof_size = buf[SIG_LEN + 1 + 5];
    }
    else
        return -1;

    if (sizeof_addr != 8 || sizeof_size != 8)
        return -1;

    /* Superblock v2/v3: signature, version, addr size, length size, flags,
     * base address, extension address, EOF, then the root object header. */
    if (version < 2)
        return -1;

    header_size  = (size_t)(4 + 1 + 1 + sizeof_size + 4);
    entry_header = (size_t)(1 + 1 + 1 + 1 + 2 + 2 + 2 + 4 + sizeof_addr + sizeof_size);
    if (header_size != 18)
        return -1;

    for (i = 0; i + header_size + entry_header <= len; i++) {
        if (memcmp(buf + i, MDCI_SIG, 4) != 0)
            continue;
        if (buf[i + 4] != 0 || buf[i + 5] != 0)
            continue;

        image_data_len = load_le(buf + i + 6, sizeof_size);
        num_entries    = (uint32_t)load_le(buf + i + 6 + sizeof_size, 4);
        if (num_entries == 0 || image_data_len <= entry_header)
            continue;
        if (i + image_data_len > len)
            continue;

        /* Size field is the last field of the entry prefix. No parent
         * addresses follow it: the patched entry has no flush parents. */
        off = i + header_size + (entry_header - sizeof_size);
        if (off + sizeof_size > len)
            continue;

        entry_size = image_data_len - entry_header;

        /* type, flags, ring, age */
        buf[i + header_size + 0] = MDCI_TYPE_OHDR;
        buf[i + header_size + 1] = 0;
        buf[i + header_size + 2] = MDCI_RING_USER;
        buf[i + header_size + 3] = 0;
        /* child count, dirty child count, parent count: all zero */
        memset(buf + i + header_size + 4, 0, 6);
        /* lru_rank -1, not in the LRU */
        store_le(buf + i + header_size + 10, 4, (uint64_t)0xffffffffu);

        /* Root object-header address from the superblock, so a later
         * protect of the root deserializes this image. */
        {
            size_t   root_at = (size_t)SIG_LEN + 1 + 1 + 1 + 1 + (3 * sizeof_addr);
            uint64_t root_addr;

            if (root_at + sizeof_addr > len)
                return -1;
            root_addr = load_le(buf + root_at, sizeof_addr);
            if (root_addr == 0 || root_addr == UINT64_MAX)
                return -1;
            store_le(buf + i + header_size + 14, sizeof_addr, root_addr);
        }

        store_le(buf + off, sizeof_size, entry_size);

        *entry_size_out = entry_size;
        *overread_out   = (unsigned)(header_size - 1);
        return 0;
    }

    return -1;
}

static int
write_source_file(const char *path)
{
    H5AC_cache_image_config_t cfg;
    hid_t                     fapl = H5I_INVALID_HID;
    hid_t                     fid  = H5I_INVALID_HID;
    hid_t                     space = H5I_INVALID_HID;
    hid_t                     dset  = H5I_INVALID_HID;
    hsize_t                   dims[1] = {16};
    int                       data[16];
    int                       i;
    herr_t                    status;

    memset(&cfg, 0, sizeof(cfg));
    cfg.version            = H5AC__CURR_CACHE_IMAGE_CONFIG_VERSION;
    cfg.generate_image     = true;
    cfg.save_resize_status = false;
    cfg.entry_ageout       = H5AC__CACHE_IMAGE__ENTRY_AGEOUT__NONE;

    fapl = H5Pcreate(H5P_FILE_ACCESS);
    if (fapl < 0)
        return -1;
    if (H5Pset_libver_bounds(fapl, H5F_LIBVER_LATEST, H5F_LIBVER_LATEST) < 0)
        return -1;
    if (H5Pset_mdc_image_config(fapl, &cfg) < 0)
        return -1;

    fid = H5Fcreate(path, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
    if (fid < 0)
        return -1;

    space = H5Screate_simple(1, dims, NULL);
    if (space < 0)
        return -1;
    dset = H5Dcreate2(fid, "/dset", H5T_STD_I32LE, space, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if (dset < 0)
        return -1;
    for (i = 0; i < 16; i++)
        data[i] = i + 1;
    if (H5Dwrite(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, data) < 0)
        return -1;

    status = H5Dclose(dset);
    if (status < 0)
        return -1;
    if (H5Sclose(space) < 0)
        return -1;
    if (H5Fclose(fid) < 0)
        return -1;
    if (H5Pclose(fapl) < 0)
        return -1;
    return 0;
}

static unsigned char *
read_file(const char *path, size_t *len_out)
{
    FILE          *fp;
    unsigned char *buf;
    long           len;

    fp = fopen(path, "rb");
    if (fp == NULL)
        return NULL;
    if (fseek(fp, 0, SEEK_END) != 0) {
        fclose(fp);
        return NULL;
    }
    len = ftell(fp);
    if (len < 0) {
        fclose(fp);
        return NULL;
    }
    if (fseek(fp, 0, SEEK_SET) != 0) {
        fclose(fp);
        return NULL;
    }
    buf = (unsigned char *)malloc((size_t)len);
    if (buf == NULL) {
        fclose(fp);
        return NULL;
    }
    if (fread(buf, 1, (size_t)len, fp) != (size_t)len) {
        free(buf);
        fclose(fp);
        return NULL;
    }
    fclose(fp);
    *len_out = (size_t)len;
    return buf;
}

static int
write_file(const char *path, const unsigned char *buf, size_t len)
{
    FILE *fp = fopen(path, "wb");

    if (fp == NULL)
        return -1;
    if (fwrite(buf, 1, len, fp) != len) {
        fclose(fp);
        return -1;
    }
    if (fclose(fp) != 0)
        return -1;
    return 0;
}

/* Read the dataset back. Returns 0 when the values match what was written. */
static int
read_dataset(hid_t fid)
{
    hid_t  dset;
    int    data[16];
    int    i;

    dset = H5Dopen2(fid, "/dset", H5P_DEFAULT);
    if (dset < 0)
        return -1;
    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, data) < 0) {
        H5Dclose(dset);
        return -1;
    }
    if (H5Dclose(dset) < 0)
        return -1;
    for (i = 0; i < 16; i++) {
        if (data[i] != i + 1)
            return -1;
    }
    return 0;
}

/*
 * Touch the root object header. That is a metadata protect, which loads a
 * pending cache image before the header is decoded.
 */
static herr_t
touch_root(hid_t fid)
{
    H5O_info2_t info;

    memset(&info, 0, sizeof(info));
    return H5Oget_info3(fid, &info, H5O_INFO_BASIC);
}

static int
open_and_read(const char *path)
{
    hid_t fid = H5Fopen(path, H5F_ACC_RDONLY, H5P_DEFAULT);

    if (fid < 0)
        return -1;
    if (touch_root(fid) < 0) {
        H5Fclose(fid);
        return -1;
    }
    if (read_dataset(fid) < 0) {
        H5Fclose(fid);
        return -1;
    }
    if (H5Fclose(fid) < 0)
        return -1;
    return 0;
}

/* Open and close only, so a still-pending image is loaded from file close. */
static int
open_and_close(const char *path)
{
    hid_t fid = H5Fopen(path, H5F_ACC_RDONLY, H5P_DEFAULT);

    if (fid < 0)
        return -1;
    if (H5Fclose(fid) < 0)
        return -1;
    return 0;
}

int
main(int argc, char **argv)
{
    int close_only = (argc > 1 && strcmp(argv[1], "close") == 0);
    const char   *src_path     = "cache_image_stale_len_src.h5";
    const char   *benign_path  = "cache_image_stale_len_benign.h5";
    const char   *protect_path = "cache_image_stale_len_protect.h5";
    const char   *close_path   = "cache_image_stale_len_close.h5";
    unsigned char *raw         = NULL;
    size_t         raw_len     = 0;
    uint64_t       entry_size  = 0;
    unsigned       overread    = 0;
    int            protect_rc;
    int            close_rc;

    H5Eset_auto2(H5E_DEFAULT, NULL, NULL);

    if (write_source_file(src_path) < 0)
        die("could not create a file with a metadata cache image");

    raw = read_file(src_path, &raw_len);
    if (raw == NULL)
        die("could not read the source file");

    /* Keep an unpatched copy and prove a real cache image still opens. */
    if (write_file(benign_path, raw, raw_len) < 0)
        die("could not write the benign file");
    if (open_and_read(benign_path) != 0)
        die("benign cache-image file did not round-trip; the load path is not the one under test");

    if (patch_cache_image(raw, raw_len, &entry_size, &overread) != 0)
        die("could not locate a cache image with 8-byte sizes");
    if (overread != 17)
        die("patched entry does not extend 17 bytes past the image allocation");

    fprintf(stdout, "patched first entry size %llu, overread %u bytes\n",
            (unsigned long long)entry_size, overread);

    if (write_file(protect_path, raw, raw_len) < 0 || write_file(close_path, raw, raw_len) < 0)
        die("could not write crafted files");
    free(raw);

    /*
     * Metadata protect path: H5Fopen, then H5Oget_info3 / H5Dread. The first
     * of those protects loads the image. The load must fail cleanly.
     * "close" runs only the file-close loader, which is a separate call
     * into the same reconstruction.
     */
    if (!close_only) {
        protect_rc = open_and_read(protect_path);
        if (protect_rc == 0) {
            fprintf(stderr, "crafted file was accepted on the metadata-protect path\n");
            return 1;
        }
    }

    /*
     * File-close path: H5C__prep_image_for_file_close loads an image that
     * the open did not already consume. If open itself already loaded the
     * image, that open must have failed; a successful open followed by a
     * successful close means neither operation rejected the entry.
     */
    close_rc = open_and_close(close_path);
    if (close_rc == 0) {
        fprintf(stderr, "crafted file was accepted on the file-close path\n");
        return 1;
    }

    fprintf(stdout, "crafted cache image rejected on protect and close paths\n");
    return 0;
}
