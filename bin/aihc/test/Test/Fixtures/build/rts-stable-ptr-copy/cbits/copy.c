#include <Rts.h>

/* haskell-gi-base copies a stable pointer this way in csrc/hsgclosure.c. */
HsStablePtr c_copy_stable_ptr(HsStablePtr stable_ptr) {
  return getStablePtr(deRefStablePtr(stable_ptr));
}

void c_free_stable_ptr(HsStablePtr stable_ptr) {
  hs_free_stable_ptr(stable_ptr);
}

void c_free_fun_ptrs(HsFunPtr first, HsFunPtr second) {
  hs_free_fun_ptr(first);
  freeHaskellFunctionPtr((void *)second);
}
