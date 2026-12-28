#include "HsBase.h"

/* GHC's HsBase.h includes errno.h, string.h, and the POSIX headers that the
   configure script finds, so this file uses them with no include of its own,
   as the cbits of rawfilepath do. */
HsInt32 demo_open_flags(void) {
    errno = 0;
    if (strlen("") != 0 || errno != 0) {
        return -1;
    }
    return __hscore_o_rdonly() | __hscore_o_creat();
}
