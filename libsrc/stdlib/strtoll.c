#include "stdlib.h"
#include "ctype.h"  // isspace
#include "limits.h"  // CHAR_BIT
#include "stdbool.h"

extern bool _parse_sign(const unsigned char **pp);
extern unsigned long long _strtoull_sub(const unsigned char *p, const unsigned char **pp, int base,
                                        unsigned long long max);

long long strtoll(const char *p_, char **pp, int base) {
  const unsigned char *p = (const unsigned char*)p_;
  const unsigned char *orig = p;

  for (; isspace(*p); ++p)
    ;

  bool neg = _parse_sign(&p);
  const unsigned char *q;
  long long result;
  if (!neg) {
    result = _strtoull_sub(p, &q, base, (1ULL << (sizeof(long long) * CHAR_BIT - 1)) - 1);
  } else {
    result = -_strtoull_sub(p, &q, base, 1ULL << (sizeof(long long) * CHAR_BIT - 1));
  }
  if (pp != 0)
    *pp = (char*)(q == p ? orig : q);
  return result;
}
