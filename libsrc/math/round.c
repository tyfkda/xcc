#include "math.h"

#ifndef __NO_FLONUM
double round(double x) {
  return x >= 0 ? floor(x + 0.5) : ceil(x - 0.5);
}
#endif
