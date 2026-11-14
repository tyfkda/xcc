#include "stdlib.h"
#include "signal.h"

#if !defined(__wasm)
void abort(void) {
  raise(SIGABRT);
}
#endif
