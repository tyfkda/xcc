#include "stdbool.h"

bool _parse_sign(const unsigned char **pp) {
  const unsigned char *p = *pp;
  unsigned char c = *p;
  if (c == '+' || c == '-')
    *pp = p + 1;
  return c == '-';
}
