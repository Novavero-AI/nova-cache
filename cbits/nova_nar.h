/* Shim over fstatat for NovaCache.NAR's walk, which the unix package
   does not bind.  The stat struct stays on the C side, where the
   compiler knows its layout, so the Haskell binding carries no struct
   size or offsets to drift across platforms. */
#ifndef NOVA_NAR_H
#define NOVA_NAR_H

#include <sys/types.h>

int nova_nar_mode_at(int dirfd, const char *name, mode_t *mode);

#endif
