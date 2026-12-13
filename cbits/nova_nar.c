/* fstatat and AT_SYMLINK_NOFOLLOW are POSIX.1-2008, which strict C99
   declares only when asked.  The 64-bit file offsets keep a 32-bit
   libc's fstatat from refusing a file past 2 GiB with EOVERFLOW. */
#define _POSIX_C_SOURCE 200809L
#define _FILE_OFFSET_BITS 64

#include "nova_nar.h"

#include <fcntl.h>
#include <sys/stat.h>

/* The mode of the entry that name names beneath the directory dirfd,
   or beneath the working directory for AT_FDCWD, read without
   following a symlink in the entry's own place, as upstream Nix's
   dump reads each entry it archives.  Returns what fstatat returns,
   with errno as fstatat left it. */
int nova_nar_mode_at(int dirfd, const char *name, mode_t *mode)
{
    struct stat st;
    int ret = fstatat(dirfd, name, &st, AT_SYMLINK_NOFOLLOW);
    if (ret == 0) {
        *mode = st.st_mode;
    }
    return ret;
}
