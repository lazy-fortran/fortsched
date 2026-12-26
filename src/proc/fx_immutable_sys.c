/* What the leases and the collection of the store ask about its folders. */
#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#else
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>
#ifdef __linux__
#include <sys/vfs.h>
#endif
#ifdef _WIN32
#include "../../include/fx_win_store.h"
#endif

#ifndef PATH_MAX
#define PATH_MAX 4096
#endif

static int directory_flags(void)
{
    int flags = O_RDONLY;
#ifdef O_DIRECTORY
    flags |= O_DIRECTORY;
#endif
#ifdef O_NOFOLLOW
    flags |= O_NOFOLLOW;
#endif
    return flags;
}

#ifndef _WIN32
/* Walking to a directory needs only search permission on its ancestors, which
 * a sandbox or a mode such as 0311 may grant without read permission. Such an
 * ancestor is held search-only; it can anchor lookups but not be synced. */
static int open_component(int fd, const char *name, int last, int *search_only)
{
    int next = openat(fd, name, directory_flags());
    *search_only = 0;
#if defined(O_PATH) || defined(O_SEARCH)
    if (next < 0 && !last && (errno == EACCES || errno == EPERM)) {
#ifdef O_PATH
        next = openat(fd, name, O_PATH | O_DIRECTORY | O_NOFOLLOW);
#else
        next = openat(fd, name, O_SEARCH | O_DIRECTORY | O_NOFOLLOW);
#endif
        *search_only = next >= 0;
    }
#else
    (void)last;
#endif
    return next;
}
#endif

static int open_existing_directory(const char *path)
{
#ifdef _WIN32
    return fx_win_open_directory(path);
#else
    char clean[PATH_MAX], component[PATH_MAX];
    const char *cursor, *start;
    size_t n, length;
    int fd, next, search_only;
    struct stat st;
    if (path == NULL || (n = strlen(path)) == 0 || n >= sizeof(clean)) {
        errno = EINVAL;
        return -1;
    }
    memcpy(clean, path, n + 1);
    fd = open(clean[0] == '/' ? "/" : ".", directory_flags());
    if (fd < 0) return -1;
    cursor = clean;
    while (*cursor == '/') ++cursor;
    while (*cursor != '\0') {
        start = cursor;
        while (*cursor != '\0' && *cursor != '/') ++cursor;
        length = (size_t)(cursor - start);
        while (*cursor == '/') ++cursor;
        if (length == 1 && start[0] == '.') continue;
        if (length == 0 || length >= sizeof(component)) {
            close(fd);
            errno = ENAMETOOLONG;
            return -1;
        }
        memcpy(component, start, length);
        component[length] = '\0';
        next = open_component(fd, component, *cursor == '\0', &search_only);
        if (next < 0) {
            close(fd);
            return -1;
        }
        if (fstat(next, &st) != 0 || !S_ISDIR(st.st_mode)) {
            close(next);
            close(fd);
            errno = ENOTDIR;
            return -1;
        }
        close(fd);
        fd = next;
    }
    return fd;
#endif
}

/* BeeGFS flock is host-local on supported cluster mounts. Until owner
 * snapshots have cross-host serialization, deletion there must fail closed. */
int fx_immutable_gc_supported(const char *root)
{
#ifdef __linux__
    struct statfs fs;
    int fd = open_existing_directory(root);
    if (fd < 0) return -1;
    int rc = fstatfs(fd, &fs);
    close(fd);
    if (rc != 0) return -1;
    return (unsigned long)fs.f_type == 0x19830326UL ? 0 : 1;
#else
    (void)root;
    return 1;
#endif
}

/* An initialized store has both canonical object namespaces. Validate with
 * held directory descriptors before lease/GC metadata can be written. */
int fx_immutable_store_validate(const char *root)
{
    const char *classes[] = {"blobs", "trees"};
    int base = open_existing_directory(root);
    if (base < 0) return -1;
    for (size_t i = 0; i < 2; ++i) {
        int parent = openat(base, classes[i], directory_flags());
        int objects = parent < 0 ? -1 :
            openat(parent, "sha256", directory_flags());
        if (parent >= 0) close(parent);
        if (objects < 0) { close(base); return -1; }
        close(objects);
    }
    close(base);
    return 0;
}
