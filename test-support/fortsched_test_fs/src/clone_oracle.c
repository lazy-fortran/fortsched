/* What macOS itself says about cloned files, independent of the code under test. */
#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#include <stdint.h>
#include <string.h>
#include <sys/attr.h>
#include <sys/mount.h>
#include <unistd.h>
#endif

int fortsched_test_fs_is_apfs(const char *path)
{
#ifdef __APPLE__
    struct statfs info;
    if (statfs(path, &info) != 0) return -1;
    return strcmp(info.f_fstypename, "apfs") == 0;
#else
    (void)path;
    return 0;
#endif
}
int fortsched_test_fs_clone_id(const char *path, long long *id)
{
#ifdef __APPLE__
    struct attrlist wanted;
    struct { uint32_t length; attribute_set_t returned; uint64_t id; } value;
    memset(&wanted, 0, sizeof(wanted));
    memset(&value, 0, sizeof(value));
    wanted.bitmapcount = ATTR_BIT_MAP_COUNT;
    wanted.commonattr = ATTR_CMN_RETURNED_ATTRS;
    wanted.forkattr = ATTR_CMNEXT_CLONEID;
    if (getattrlist(path, &wanted, &value, sizeof(value), FSOPT_ATTR_CMN_EXTENDED) != 0)
        return -1;
    if (!(value.returned.forkattr & ATTR_CMNEXT_CLONEID)) return -1;
    *id = (long long)value.id;
    return 0;
#else
    (void)path; (void)id;
    return -1;
#endif
}
