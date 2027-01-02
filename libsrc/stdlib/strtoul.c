#include "stdlib.h"

extern unsigned long long _strtoull_sub(const unsigned char *p, const unsigned char **pp, int base,
                                        unsigned long long max);

unsigned long strtoul(const char *p_, char **pp, int base) {
  const unsigned char *p = (const unsigned char*)p_;
  const unsigned char *orig = p;
  if (*p == '+')
    ++p;
  const unsigned char *q;
  unsigned long result = _strtoull_sub(p, &q, base, -1UL);
  if (pp != 0)
    *pp = (char*)(q == p ? orig : q);
  return result;
}
