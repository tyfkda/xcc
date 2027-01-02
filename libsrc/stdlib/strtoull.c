#include "stdlib.h"
#include "ctype.h"  // isspace

extern unsigned long long _strtoull_sub(const unsigned char *p, const unsigned char **pp, int base,
                                        unsigned long long max);

unsigned long long strtoull(const char *p_, char **pp, int base) {
  const unsigned char *p = (const unsigned char*)p_;
  const unsigned char *orig = p;

  for (; isspace(*p); ++p)
    ;

  if (*p == '+')
    ++p;
  const unsigned char *q;
  unsigned long long result = _strtoull_sub(p, &q, base, -1ULL);
  if (pp != 0)
    *pp = (char*)(q == p ? orig : q);
  return result;
}
