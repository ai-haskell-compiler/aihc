/*
 * A weak definition of incrementUserEra of GHC.Profiling.Eras.
 *
 * The released aihc builds this package with its own core libraries. Their
 * runtime has no eras. Thus, this weak definition lets the compiler link
 * with that runtime, and the call then has no effect. A runtime with eras
 * has a strong definition in aihc_runtime.c, and the linker uses it in
 * place of this one. See docs/aihc-manual/src/developers/heap-eras.md.
 *
 * Remove this file when a release has GHC.Profiling.Eras. Then, import
 * incrementUserEra from that module.
 */

#include <stdint.h>

__attribute__((weak)) uint64_t incrementUserEra(uint64_t increment) {
  (void)increment;
  return 0;
}
