/*
 * Interpose malloc for allocations whose size is listed in GUARD_ALLOC_SIZES
 * and place a PROT_NONE page immediately after the requested bytes.
 *
 * h5debug's local-heap image is malloc'd at exactly the on-disk block size
 * (plus the H5FL block header). An unbounded %s of an unterminated name reads
 * the next byte and faults. A print limited to the bytes remaining in the
 * block does not.
 *
 * Sizes must be multiples of 16 so the returned pointer stays aligned and the
 * guard can start on the following page boundary.
 */
#define _GNU_SOURCE

#include <dlfcn.h>
#include <errno.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#define MAX_GUARDS 16
#define MAX_META   4096

static void *(*real_malloc)(size_t);
static void (*real_free)(void *);
static void *(*real_realloc)(void *, size_t);
static void *(*real_calloc)(size_t, size_t);

static char   boot[1 << 20];
static size_t boot_off;
static int    ready;
static __thread int in_hook;

static size_t guards[MAX_GUARDS];
static int    n_guards;
static int    sizes_loaded;

struct meta {
    int    used;
    void  *user;
    void  *map;
    size_t map_len;
    size_t user_size;
};

static struct meta metas[MAX_META];
static int          lock_word;

static void
spin_lock(void)
{
    while (__sync_lock_test_and_set(&lock_word, 1))
        ;
}

static void
spin_unlock(void)
{
    __sync_lock_release(&lock_word);
}

static int
is_boot(const void *p)
{
    return p >= (const void *)boot && p < (const void *)(boot + sizeof(boot));
}

static void *
boot_alloc(size_t n)
{
    n = (n + 15u) & ~(size_t)15u;
    if (n == 0)
        n = 16;
    if (boot_off + n > sizeof(boot))
        _exit(97);
    void *p = boot + boot_off;
    boot_off += n;
    return p;
}

static void
resolve(void)
{
    real_malloc  = dlsym(RTLD_NEXT, "malloc");
    real_free    = dlsym(RTLD_NEXT, "free");
    real_realloc = dlsym(RTLD_NEXT, "realloc");
    real_calloc  = dlsym(RTLD_NEXT, "calloc");
    ready        = 1;
}

static void
load_sizes(void)
{
    const char *env;
    const char *p;

    if (sizes_loaded)
        return;
    sizes_loaded = 1;
    env          = getenv("GUARD_ALLOC_SIZES");
    if (!env)
        return;
    p = env;
    while (*p && n_guards < MAX_GUARDS) {
        char         *end = NULL;
        unsigned long v   = strtoul(p, &end, 10);

        if (end == p)
            break;
        if (v > 0 && (v % 16u) == 0)
            guards[n_guards++] = (size_t)v;
        if (*end != ',')
            break;
        p = end + 1;
    }
}

static int
should_guard(size_t size)
{
    int i;

    for (i = 0; i < n_guards; i++)
        if (guards[i] == size)
            return 1;
    return 0;
}

static void *
guard_alloc(size_t size)
{
    long   page = sysconf(_SC_PAGESIZE);
    size_t npages;
    size_t map_len;
    void  *map;
    void  *guard;
    void  *user;
    int    slot;
    int    i;

    if (page <= 0)
        return NULL;
    npages  = (size + (size_t)page - 1) / (size_t)page;
    map_len = (npages + 1) * (size_t)page;
    map     = mmap(NULL, map_len, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (map == MAP_FAILED)
        return NULL;
    guard = (char *)map + npages * (size_t)page;
    if (mprotect(guard, (size_t)page, PROT_NONE) != 0) {
        munmap(map, map_len);
        return NULL;
    }
    user = (char *)guard - size;

    spin_lock();
    slot = -1;
    for (i = 0; i < MAX_META; i++) {
        if (!metas[i].used) {
            slot = i;
            break;
        }
    }
    if (slot < 0) {
        spin_unlock();
        munmap(map, map_len);
        return NULL;
    }
    metas[slot].used      = 1;
    metas[slot].user      = user;
    metas[slot].map       = map;
    metas[slot].map_len   = map_len;
    metas[slot].user_size = size;
    spin_unlock();
    return user;
}

static int
take_meta(void *user, struct meta *out)
{
    int i;

    spin_lock();
    for (i = 0; i < MAX_META; i++) {
        if (metas[i].used && metas[i].user == user) {
            *out           = metas[i];
            metas[i].used  = 0;
            spin_unlock();
            return 1;
        }
    }
    spin_unlock();
    return 0;
}

static int
peek_meta(void *user, struct meta *out)
{
    int i;

    spin_lock();
    for (i = 0; i < MAX_META; i++) {
        if (metas[i].used && metas[i].user == user) {
            *out = metas[i];
            spin_unlock();
            return 1;
        }
    }
    spin_unlock();
    return 0;
}

void *
malloc(size_t size)
{
    if (!ready) {
        if (in_hook)
            return boot_alloc(size ? size : 1);
        in_hook = 1;
        resolve();
        in_hook = 0;
    }
    if (in_hook)
        return boot_alloc(size ? size : 1);
    load_sizes();
    if (size && should_guard(size)) {
        void *p = guard_alloc(size);
        if (p)
            return p;
    }
    return real_malloc(size);
}

void
free(void *p)
{
    struct meta m;

    if (!p || is_boot(p))
        return;
    if (!ready) {
        if (in_hook)
            return;
        in_hook = 1;
        resolve();
        in_hook = 0;
    }
    if (take_meta(p, &m)) {
        munmap(m.map, m.map_len);
        return;
    }
    real_free(p);
}

void *
calloc(size_t n, size_t sz)
{
    size_t total;
    void  *p;

    if (!ready) {
        if (in_hook) {
            if (n && sz > SIZE_MAX / n)
                return NULL;
            total = n * sz;
            p     = boot_alloc(total ? total : 1);
            memset(p, 0, total);
            return p;
        }
        in_hook = 1;
        resolve();
        in_hook = 0;
    }
    if (n && sz > SIZE_MAX / n)
        return NULL;
    total = n * sz;
    load_sizes();
    if (should_guard(total)) {
        p = guard_alloc(total ? total : 1);
        if (!p)
            return NULL;
        if (total)
            memset(p, 0, total);
        return p;
    }
    return real_calloc(n, sz);
}

void *
realloc(void *p, size_t size)
{
    struct meta m;
    void       *np;
    size_t      copy;

    if (!p)
        return malloc(size);
    if (size == 0) {
        free(p);
        return NULL;
    }
    if (is_boot(p))
        return NULL;
    if (!ready) {
        in_hook = 1;
        resolve();
        in_hook = 0;
    }
    if (peek_meta(p, &m)) {
        np = malloc(size);
        if (!np)
            return NULL;
        copy = m.user_size < size ? m.user_size : size;
        memcpy(np, p, copy);
        free(p);
        return np;
    }
    return real_realloc(p, size);
}
