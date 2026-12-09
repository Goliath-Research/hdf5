/*
 * Spec for the local-heap debug over-read in h5debug.
 *
 * H5G_node_debug prints symbol-table names with fprintf %s, and
 * H5G__ent_debug does the same for a cached soft-link target. Both pointers
 * come from H5HL_offset_into, which only checks that the starting offset
 * lies inside the heap block. A name with no NUL before the end of the
 * on-disk block is therefore read past the heap image.
 *
 * These tests build an old-style file, strip the terminator (and every
 * later 0 byte) from either the link name or the soft-link target, and run
 * the installed h5debug on that symbol node with the group's heap address.
 * Allocations of the heap image's malloc size are given a guard page on the
 * next byte, so the unbounded read faults.
 *
 * The tests fail while that read is present and pass once every such print
 * is limited to the bytes remaining in the heap block.
 *
 * Not covered: H5G__node_debug_key (B-tree key names, H5Gnode.c). h5debug
 * reaches it only through H5B_debug, and H5B_debug leaves
 * H5B_cache_ud_t.exp_level uninitialized (H5Bdbg.c). The node loader then
 * rejects the tree (H5Bcache.c, "level is not as expected") before any key
 * is printed, on this build, for a valid symbol-table B-tree. The same
 * unbounded %s is still in H5G__node_debug_key.
 */
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#include "hdf5.h"

#define HARD_NAME "hardname"
#define SOFT_NAME "softname"
#define SOFT_VAL  "/hardname"
#define HEAP_HINT 104u

/* On-disk local-heap prefix for the default 8-byte size and address fields. */
#define HEAP_HDR 32u
#define ENT_SIZE 40u
#define H5HL_FREE_NULL 1u

typedef struct {
    uint64_t addr;
    uint64_t dsize;
    uint64_t daddr;
    int      little;
} heap_t;

typedef struct {
    uint64_t addr;
    uint64_t name_off;
    uint64_t header;
    uint32_t type;
    uint32_t lval_off;
} entry_t;

static void
die(const char *msg)
{
    fprintf(stderr, "harness error: %s\n", msg);
    exit(2);
}

static uint64_t
rd_int(const unsigned char *p, int n, int little)
{
    uint64_t v = 0;
    int      i;

    if (little) {
        for (i = n - 1; i >= 0; i--)
            v = (v << 8) | p[i];
    }
    else {
        for (i = 0; i < n; i++)
            v = (v << 8) | p[i];
    }
    return v;
}

static void
wr_int(unsigned char *p, int n, int little, uint64_t v)
{
    int i;

    if (little) {
        for (i = 0; i < n; i++) {
            p[i] = (unsigned char)(v & 0xffu);
            v >>= 8;
        }
    }
    else {
        for (i = n - 1; i >= 0; i--) {
            p[i] = (unsigned char)(v & 0xffu);
            v >>= 8;
        }
    }
}

static unsigned char *
read_file(const char *path, size_t *len_out)
{
    FILE          *fp = fopen(path, "rb");
    unsigned char *buf;
    long           n;

    if (!fp)
        die("open file");
    if (fseek(fp, 0, SEEK_END) != 0)
        die("seek");
    n = ftell(fp);
    if (n < 0)
        die("ftell");
    rewind(fp);
    buf = malloc((size_t)n);
    if (!buf)
        die("malloc file");
    if (fread(buf, 1, (size_t)n, fp) != (size_t)n)
        die("read file");
    fclose(fp);
    *len_out = (size_t)n;
    return buf;
}

static void
write_file(const char *path, const unsigned char *buf, size_t len)
{
    FILE *fp = fopen(path, "wb");

    if (!fp)
        die("write open");
    if (fwrite(buf, 1, len, fp) != len)
        die("write");
    fclose(fp);
}

static int
plausible_heap(const unsigned char *buf, size_t len, size_t at, int little, heap_t *out)
{
    uint64_t dsize, daddr;

    if (at + HEAP_HDR > len)
        return 0;
    if (memcmp(buf + at, "HEAP", 4) != 0)
        return 0;
    if (buf[at + 4] != 0)
        return 0;
    dsize = rd_int(buf + at + 8, 8, little);
    daddr = rd_int(buf + at + 24, 8, little);
    if (dsize == 0 || dsize > 1024 * 1024)
        return 0;
    if (daddr >= len || dsize > len - daddr)
        return 0;
    /* The data block must actually contain the link name we inserted. */
    if (dsize < 8 || memmem(buf + daddr, (size_t)dsize, HARD_NAME, strlen(HARD_NAME)) == NULL)
        return 0;
    out->addr   = (uint64_t)at;
    out->dsize  = dsize;
    out->daddr  = daddr;
    out->little = little;
    return 1;
}

static int
find_heap(const unsigned char *buf, size_t len, heap_t *out)
{
    size_t at = 0;

    while (at + 4 < len) {
        const unsigned char *hit = memmem(buf + at, len - at, "HEAP", 4);
        size_t               pos;

        if (!hit)
            break;
        pos = (size_t)(hit - buf);
        if (plausible_heap(buf, len, pos, 1, out) || plausible_heap(buf, len, pos, 0, out))
            return 1;
        at = pos + 1;
    }
    return 0;
}

static int
find_soft_entry(const unsigned char *buf, size_t len, const heap_t *heap, entry_t *name_ent, entry_t *soft_ent)
{
    size_t at = 0;
    int    saw_name = 0;
    int    saw_soft = 0;

    while (at + 4 < len) {
        const unsigned char *hit = memmem(buf + at, len - at, "SNOD", 4);
        size_t               pos;
        unsigned             nsyms;
        unsigned             u;
        size_t               off;

        if (!hit)
            break;
        pos = (size_t)(hit - buf);
        at  = pos + 1;
        if (pos + 8 > len || buf[pos + 4] != 1)
            continue;
        nsyms = (unsigned)rd_int(buf + pos + 6, 2, heap->little);
        if (nsyms == 0 || nsyms > 64)
            continue;
        if (pos + 8 + (size_t)nsyms * ENT_SIZE > len)
            continue;
        off = pos + 8;
        for (u = 0; u < nsyms; u++, off += ENT_SIZE) {
            uint64_t name_off = rd_int(buf + off, 8, heap->little);
            uint32_t type     = (uint32_t)rd_int(buf + off + 16, 4, heap->little);
            uint32_t lval     = (uint32_t)rd_int(buf + off + 24, 4, heap->little);

            if (name_off >= heap->dsize)
                continue;
            if (heap->daddr + name_off + strlen(HARD_NAME) <= len &&
                memcmp(buf + heap->daddr + name_off, HARD_NAME, strlen(HARD_NAME)) == 0 && type == 0) {
                name_ent->addr     = (uint64_t)pos;
                name_ent->name_off = name_off;
                name_ent->header   = rd_int(buf + off + 8, 8, heap->little);
                name_ent->type     = type;
                name_ent->lval_off = 0;
                saw_name           = 1;
            }
            if (type == 2 && lval < heap->dsize &&
                heap->daddr + lval + strlen(SOFT_VAL) <= len &&
                memcmp(buf + heap->daddr + lval, SOFT_VAL, strlen(SOFT_VAL)) == 0) {
                soft_ent->addr     = (uint64_t)pos;
                soft_ent->name_off = name_off;
                soft_ent->header   = rd_int(buf + off + 8, 8, heap->little);
                soft_ent->type     = type;
                soft_ent->lval_off = lval;
                saw_soft           = 1;
            }
        }
    }
    return saw_name && saw_soft && name_ent->addr == soft_ent->addr;
}

/*
 * Drop the free-list head so the heap still loads, then replace every byte
 * from `from` to the end of the data block with 'A'. The printed string then
 * has no terminator inside the block.
 */
static void
unterminate_from(unsigned char *buf, size_t len, const heap_t *heap, uint64_t from)
{
    uint64_t i;

    if (heap->addr + 24 > len || heap->daddr + heap->dsize > len || from >= heap->dsize)
        die("unterminate range");
    wr_int(buf + heap->addr + 16, 8, heap->little, H5HL_FREE_NULL);
    for (i = from; i < heap->dsize; i++)
        buf[heap->daddr + i] = (unsigned char)'A';
}

static int
capture(const char *h5debug, const char *guard_so, const char *file, uint64_t addr, uint64_t heap_addr,
        size_t guard_size, char **out, int *status, int *signal_out)
{
    int   out_pipe[2];
    pid_t pid;
    char  addr_buf[64];
    char  heap_buf[64];
    char  guard_buf[64];
    char *text;
    size_t cap = 0;
    size_t used = 0;

    if (pipe(out_pipe) != 0)
        die("pipe");
    pid = fork();
    if (pid < 0)
        die("fork");
    if (pid == 0) {
        char so_path[4096];

        if (realpath(guard_so, so_path) == NULL)
            _exit(99);
        dup2(out_pipe[1], STDOUT_FILENO);
        dup2(out_pipe[1], STDERR_FILENO);
        close(out_pipe[0]);
        close(out_pipe[1]);
        snprintf(guard_buf, sizeof(guard_buf), "%zu", guard_size);
        setenv("GUARD_ALLOC_SIZES", guard_buf, 1);
        setenv("LD_PRELOAD", so_path, 1);
        snprintf(addr_buf, sizeof(addr_buf), "%llu", (unsigned long long)addr);
        snprintf(heap_buf, sizeof(heap_buf), "%llu", (unsigned long long)heap_addr);
        execl(h5debug, h5debug, file, addr_buf, heap_buf, (char *)NULL);
        _exit(98);
    }
    close(out_pipe[1]);
    text = NULL;
    for (;;) {
        char   tmp[4096];
        ssize_t n = read(out_pipe[0], tmp, sizeof(tmp));

        if (n == 0)
            break;
        if (n < 0) {
            if (errno == EINTR)
                continue;
            die("read pipe");
        }
        if (used + (size_t)n + 1 > cap) {
            cap  = (cap + (size_t)n + 1) * 2;
            text = realloc(text, cap);
            if (!text)
                die("realloc output");
        }
        memcpy(text + used, tmp, (size_t)n);
        used += (size_t)n;
        text[used] = '\0';
    }
    close(out_pipe[0]);
    if (!text) {
        text    = calloc(1, 1);
        if (!text)
            die("calloc output");
    }
    {
        int st = 0;
        if (waitpid(pid, &st, 0) < 0)
            die("waitpid");
        if (WIFSIGNALED(st)) {
            *signal_out = WTERMSIG(st);
            *status     = -1;
        }
        else {
            *signal_out = 0;
            *status     = WEXITSTATUS(st);
        }
    }
    *out = text;
    return 0;
}

static int
output_has(const char *text, const char *needle)
{
    return text && strstr(text, needle) != NULL;
}

/*
 * A heap string printed with %s or %.*s. Returns 0 when every printed value
 * is a prefix of the bytes that actually sit in the heap block.
 */
static int
printed_values_in_bounds(const char *text, const unsigned char *data, size_t dsize)
{
    const char *p = text;

    if (!text)
        return 0;
    while ((p = strstr(p, "Name:")) != NULL) {
        const char *tick = strchr(p, '`');
        const char *nl   = strchr(p, '\n');
        const char *endq;
        size_t      len;

        if (!tick || (nl && tick > nl)) {
            p += 5;
            continue;
        }
        tick++;
        endq = strchr(tick, '\'');
        if (!endq || (nl && endq > nl))
            return 0;
        len = (size_t)(endq - tick);
        if (len > dsize)
            return 0;
        /* The bytes must occur together somewhere in the heap image. */
        if (len && memmem(data, dsize, tick, len) == NULL)
            return 0;
        p = endq + 1;
    }
    p = text;
    while ((p = strstr(p, "Link value:")) != NULL) {
        const char *nl = strchr(p, '\n');
        const char *s;
        size_t      len;

        if (!nl)
            return 0;
        s = p + strlen("Link value:");
        while (s < nl && (*s == ' ' || *s == '\t'))
            s++;
        len = (size_t)(nl - s);
        if (len > dsize)
            return 0;
        if (len && memmem(data, dsize, s, len) == NULL)
            return 0;
        p = nl + 1;
    }
    return 1;
}

static int
self_test_guard(const char *guard_so, size_t guard_size)
{
    char  buf[64];
    pid_t pid;
    int   st = 0;

    snprintf(buf, sizeof(buf), "%zu", guard_size);
    pid = fork();
    if (pid < 0)
        die("fork self-test");
    if (pid == 0) {
        char so_path[4096];

        if (realpath(guard_so, so_path) == NULL)
            _exit(99);
        setenv("GUARD_ALLOC_SIZES", buf, 1);
        setenv("LD_PRELOAD", so_path, 1);
        /* Re-exec so the preload applies to this allocation. */
        execl("/proc/self/exe", "guard-self-test", "--guard-self-test", buf, (char *)NULL);
        _exit(98);
    }
    if (waitpid(pid, &st, 0) < 0)
        die("wait self-test");
    if (WIFSIGNALED(st) && (WTERMSIG(st) == SIGSEGV || WTERMSIG(st) == SIGBUS))
        return 1;
    fprintf(stderr, "guard self-test did not fault (status %d)\n",
            WIFEXITED(st) ? WEXITSTATUS(st) : st);
    return 0;
}

static void
guard_self_test_child(size_t size)
{
    unsigned char *p = malloc(size);

    if (!p)
        _exit(3);
    p[size - 1] = 0x41;
    /* One byte past the request. The guard page must fault here. */
    p[size] = 0x42;
    _exit(0);
}

static int
run_case(const char *title, const char *h5debug, const char *guard_so, const char *path, uint64_t snod,
         uint64_t heap_addr, size_t guard_size, const unsigned char *data, size_t dsize, int expect_safe,
         const char *must_contain)
{
    char *text = NULL;
    int   status = 0;
    int   sig    = 0;
    int   safe;

    capture(h5debug, guard_so, path, snod, heap_addr, guard_size, &text, &status, &sig);
    safe = (sig == 0 && status == 0 && output_has(text, "Symbol Table Node") &&
            printed_values_in_bounds(text, data, dsize) && !output_has(text, "AddressSanitizer") &&
            !output_has(text, "heap-buffer-overflow"));
    if (must_contain && !output_has(text, must_contain))
        safe = 0;

    printf("%s: signal=%d exit=%d safe=%d\n", title, sig, status, safe);
    if (!safe)
        fwrite(text ? text : "", 1, text ? strlen(text) : 0, stdout);
    free(text);
    if (expect_safe)
        return safe ? 0 : 1;
    /* Vulnerable behavior is a fault or an out-of-bounds print. */
    return safe ? 1 : 0;
}

static int
create_base(const char *path)
{
    hid_t   fapl, fcpl, file, space, dset;
    hsize_t dim = 1;
    herr_t  st;

    fapl = H5Pcreate(H5P_FILE_ACCESS);
    fcpl = H5Pcreate(H5P_FILE_CREATE);
    if (fapl < 0 || fcpl < 0)
        return -1;
    if (H5Pset_libver_bounds(fapl, H5F_LIBVER_EARLIEST, H5F_LIBVER_V18) < 0)
        return -1;
    st = H5Pset_local_heap_size_hint(fcpl, HEAP_HINT);
    if (st < 0)
        return -1;
    file = H5Fcreate(path, H5F_ACC_TRUNC, fcpl, fapl);
    if (file < 0)
        return -1;
    space = H5Screate_simple(1, &dim, NULL);
    dset  = H5Dcreate2(file, HARD_NAME, H5T_NATIVE_INT, space, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if (dset < 0)
        return -1;
    if (H5Lcreate_soft(SOFT_VAL, file, SOFT_NAME, H5P_DEFAULT, H5P_DEFAULT) < 0)
        return -1;
    H5Dclose(dset);
    H5Sclose(space);
    H5Fclose(file);
    H5Pclose(fapl);
    H5Pclose(fcpl);
    return 0;
}

int
main(int argc, char **argv)
{
    const char    *h5debug;
    const char    *guard_so;
    unsigned char *base;
    size_t         base_len = 0;
    heap_t         heap;
    entry_t        hard;
    entry_t        soft;
    size_t         fl_hdr;
    size_t         guard_size;
    char           dir[] = "/tmp/h5debug-heap-XXXXXX";
    char           base_path[256];
    char           name_path[256];
    char           soft_path[256];
    unsigned char *name_buf;
    unsigned char *soft_buf;
    int            failed = 0;

    if (argc >= 3 && strcmp(argv[1], "--guard-self-test") == 0) {
        guard_self_test_child((size_t)strtoul(argv[2], NULL, 10));
        return 0;
    }
    if (argc != 3) {
        fprintf(stderr, "usage: %s <h5debug> <guard_malloc.so>\n", argv[0]);
        return 2;
    }
    h5debug  = argv[1];
    guard_so = argv[2];

    /*
     * H5FL_blk_list_t is the header malloc'd in front of the heap image.
     * Match the library union in H5FL.c so the guard sits on the first byte
     * past dblk_image[dblk_size].
     */
    {
        typedef union {
            size_t  size;
            void   *next;
            double  unused1;
            haddr_t unused2;
        } fl_hdr_t;
        fl_hdr = sizeof(fl_hdr_t);
    }

    if (!mkdtemp(dir))
        die("mkdtemp");
    snprintf(base_path, sizeof(base_path), "%s/base.h5", dir);
    snprintf(name_path, sizeof(name_path), "%s/name.h5", dir);
    snprintf(soft_path, sizeof(soft_path), "%s/soft.h5", dir);
    if (create_base(base_path) < 0)
        die("create hdf5 file");

    base = read_file(base_path, &base_len);
    if (!find_heap(base, base_len, &heap))
        die("local heap not found");
    memset(&hard, 0, sizeof(hard));
    memset(&soft, 0, sizeof(soft));
    if (!find_soft_entry(base, base_len, &heap, &hard, &soft))
        die("symbol node entries not found");
    if ((fl_hdr + (size_t)heap.dsize) % 16u != 0)
        die("heap malloc size is not 16-aligned; guard page would not sit on the next byte");
    guard_size = fl_hdr + (size_t)heap.dsize;
    printf("heap addr=%llu dsize=%llu snod=%llu hard_off=%llu soft_name_off=%llu lval_off=%u guard=%zu\n",
           (unsigned long long)heap.addr, (unsigned long long)heap.dsize, (unsigned long long)hard.addr,
           (unsigned long long)hard.name_off, (unsigned long long)soft.name_off, soft.lval_off, guard_size);

    if (!self_test_guard(guard_so, guard_size))
        die("guard page does not catch a one-byte over-read");

    /* Opening the file and dumping the superblock must not itself fault. */
    {
        char *text = NULL;
        int   status = 0, sig = 0;

        capture(h5debug, guard_so, base_path, 0, 0, guard_size, &text, &status, &sig);
        if (sig != 0 || status != 0 || !output_has(text, "File Super Block")) {
            fwrite(text ? text : "", 1, text ? strlen(text) : 0, stdout);
            die("superblock debug failed under the guard");
        }
        free(text);
    }

    failed |= run_case("control terminated names", h5debug, guard_so, base_path, hard.addr, heap.addr,
                       guard_size, base + heap.daddr, (size_t)heap.dsize, 1, HARD_NAME);
    {
        char *text   = NULL;
        int   status = 0;
        int   sig    = 0;

        /* The control file must still show the soft-link target, so a later
         * change that drops link printing is not mistaken for a fix. */
        capture(h5debug, guard_so, base_path, hard.addr, heap.addr, guard_size, &text, &status, &sig);
        if (sig != 0 || status != 0 || !output_has(text, SOFT_VAL) || !output_has(text, SOFT_NAME)) {
            fwrite(text ? text : "", 1, text ? strlen(text) : 0, stdout);
            die("control run did not print the terminated soft link");
        }
        free(text);
    }

    name_buf = malloc(base_len);
    soft_buf = malloc(base_len);
    if (!name_buf || !soft_buf)
        die("malloc variants");
    memcpy(name_buf, base, base_len);
    memcpy(soft_buf, base, base_len);
    unterminate_from(name_buf, base_len, &heap, hard.name_off);
    unterminate_from(soft_buf, base_len, &heap, soft.lval_off);
    write_file(name_path, name_buf, base_len);
    write_file(soft_path, soft_buf, base_len);

    /*
     * expect_safe == 1: the case passes only when h5debug stays inside the
     * heap. That is false today and true after the print is bounded.
     */
    failed |= run_case("unterminated symbol name", h5debug, guard_so, name_path, hard.addr, heap.addr,
                       guard_size, name_buf + heap.daddr, (size_t)heap.dsize, 1, NULL);
    failed |= run_case("unterminated soft link target", h5debug, guard_so, soft_path, hard.addr, heap.addr,
                       guard_size, soft_buf + heap.daddr, (size_t)heap.dsize, 1, NULL);

    free(base);
    free(name_buf);
    free(soft_buf);
    return failed ? 1 : 0;
}
