#include "stdio.h"

#include "ctype.h"
#include "limits.h"
#include "stdarg.h"
#include "stdbool.h"
#include "stdint.h"  // uintptr_t
#include "string.h"
#include "sys/types.h"

#include "_file.h"  // _fputc

#define PRINTF_BUFSIZ  (32)
#define MIN(a, b)  ((a) < (b) ? (a) : (b))
#define SIGN(p)  ((p) ? '+' : '-')
#define STATIC_ASSERT(cond)  char __dummy[(cond) ? 0 : -1]; (void)__dummy

static const char kHexDigits[] = "0123456789abcdef";
static const char kUpperHexDigits[] = "0123456789ABCDEF";

static int putnstr(FILE *fp, int n, const char *s) {
  int i;
  for (i = 0; i < n && s[i] != '\0'; ++i)
    ;
  return fwrite(s, 1, i, fp);
}

static void putpadding(FILE *fp, int m, char padding) {
  if (m <= 0)
    return;
  char buf[16];
  int n = MIN(m, (int)sizeof(buf));
  memset(buf, padding, n);
  do {
    int i = MIN(m, n);
    fwrite(buf, 1, i, fp);
    m -= i;
  } while (m > 0);
}

static int snprintullong(FILE *fp, unsigned long long x, int base, const char *digits, int order,
                         int padding) {
  char buf[32];
  STATIC_ASSERT(sizeof(buf) >= (sizeof(long long) * CHAR_BIT + 2) / 3);
  unsigned int i = 0, o = 0;

  do {
    buf[sizeof(buf) - (++i)] = digits[x % base];
    x /= base;
  } while (x != 0);

  if (i < (unsigned int)order) {
    unsigned int d = (unsigned int)order - i;
    putpadding(fp, d, padding);
    o += d;
  }
  return o + fwrite(&buf[sizeof(buf) - i], 1, i, fp);
}

static char *snprintullong2(char *bufend, unsigned long long x, int base, const char *digits) {
  char *p = bufend;
  *(--p) = '\0';
  do {
    *(--p) = digits[x % base];
    x /= base;
  } while (x != 0);
  return p;
}

static int snprintstr(FILE *fp, const char *s, int order, int suborder, bool leftalign,
                      char padding) {
  size_t len = strlen(s);
  if (suborder > 0)
    len = MIN(len, (unsigned int)suborder);
  if (order <= 0 || len >= (unsigned int)order) {
    putnstr(fp, len, s);
    return len;
  } else {
    if (leftalign) {
      putnstr(fp, len, s);
      putpadding(fp, order - len, padding);
    } else {
      putpadding(fp, order - len, padding);
      putnstr(fp, len, s);
    }
    return order;
  }
}

static int sprintsign(FILE *fp, bool negative, bool force, int *porder) {
  int o = 0;
  if (negative) {
    _fputc('-', fp);
    ++o;
  } else if (force) {
    _fputc('+', fp);
    ++o;
  }
  if (*porder > 1 && o > 0)
    *porder -= o;
  return o;
}

#ifndef __NO_FLONUM
#include "math.h"  // isfinite, signbit

static long double pow10(int order) {
  long double a = 1, x = 10;
  for (; order > 0; order >>= 1) {
    if ((order & 1) != 0)
      a *= x;
    x *= x;
  }
  return a;
}

// Float conversions (%f %F %e %E %g %G) following C99: field width, the
// '-', '0', '+' and '#' flags, and precision (including .0).

// The exact rounding error of the product p = a * b (Dekker's two-product,
// for 53-bit doubles: long double is a double on this target). Its sign says
// whether the true product is above or below p.
static long double product_error(long double a, long double b, long double p) {
  const long double split = 134217729.0;  // 2^27 + 1
  long double t = split * a;
  long double ahi = t - (t - a), alo = a - ahi;
  t = split * b;
  long double bhi = t - (t - b), blo = b - bhi;
  return ((ahi * bhi - p) + ahi * blo + alo * bhi) + alo * blo;
}

// Appends `x` (0 <= x < 1e18) with `prec` decimals to `p`; returns the end.
// Rounds to nearest using the exact value of x, and true ties to even, as glibc does.
// Digits past the 18th decimal are written as zeros.
static char *put_fixed(char *p, long double x, int prec, bool alt) {
  int extra = 0;
  if (prec > 18) {
    extra = (prec > 300 ? 300 : prec) - 18;
    prec = 18;
  }
  unsigned long long int_part = (unsigned long long)x;
  long double one = pow10(prec);
  long double part = x - (long double)int_part;
  long double scaled = part * one;
  unsigned long long frac = (unsigned long long)scaled;
  long double rest = scaled - (long double)frac;
  if (rest == 0.5) {
    // Looks like a tie, but the multiplication may have rounded: 0.05 * 10 is
    // just over 0.5 exactly, so it rounds up; 2.5 really is a tie, so it goes to even.
    long double err = product_error(part, one, scaled);
    if (err > 0 || (err == 0 && ((prec > 0 ? frac : int_part) & 1) != 0))
      ++frac;
  } else if (rest > 0.5) {
    ++frac;
  }
  if ((long double)frac >= one) {
    ++int_part;
    frac -= (unsigned long long)one;
  }
  char digits[24];
  int n = 0;
  do {
    digits[n++] = '0' + (char)(int_part % 10);
    int_part /= 10;
  } while (int_part != 0);
  while (n > 0)
    *p++ = digits[--n];
  if (prec > 0 || alt)
    *p++ = '.';
  for (int i = prec - 1; i >= 0; --i) {
    p[i] = '0' + (char)(frac % 10);
    frac /= 10;
  }
  p += prec;
  for (; extra > 0; --extra)
    *p++ = '0';
  return p;
}

// Splits x > 0 into m * 10^e with 1 <= m < 10.
static int decimal_exponent(long double *px) {
  static const long double kPowers[] = {
    1e256, 1e128, 1e64, 1e32, 1e16, 1e8, 1e4, 1e2, 1e1
  };
  const int N = sizeof(kPowers) / sizeof(*kPowers);
  const int kPowerIndex = 256;

  long double x = *px;
  int e = 0;

  if (x >= 10) {
    for (int i = 0; i < N; ++i) {
      long double p = kPowers[i];
      if (x >= p) {
        x /= p;
        e += kPowerIndex >> i;
      }
    }
  } else if (x < 1) {
    for (int i = 0; i < N; ++i) {
      long double y = x * kPowers[i];
      if (y < 10.0) {
        x = y;
        e -= kPowerIndex >> i;
      }
    }
  }
  *px = x;
  return e;
}

static char *put_scientific(char *p, long double x, int prec, bool alt, bool upper, int *pexp) {
  int e = 0;
  if (x != 0) {
    e = decimal_exponent(&x);
    // Rounding can carry to 10.0: renormalise.
    long double one = pow10(prec > 18 ? 18 : prec);
    if ((long double)(unsigned long long)(x * one + 0.5) >= 10 * one) {
      x /= 10;
      ++e;
    }
  }
  p = put_fixed(p, x, prec, alt);
  *p++ = upper ? 'E' : 'e';
  *p++ = e < 0 ? '-' : '+';
  int ae = e < 0 ? -e : e;
  if (ae >= 100)
    *p++ = '0' + (char)(ae / 100);
  *p++ = '0' + (char)((ae / 10) % 10);
  *p++ = '0' + (char)(ae % 10);
  if (pexp != NULL)
    *pexp = e;
  return p;
}

static char *strip_zeros(char *start, char *p) {
  char *dot = NULL;
  for (char *q = start; q < p; ++q)
    if (*q == '.')
      dot = q;
  if (dot == NULL)
    return p;
  while (p > dot + 1 && p[-1] == '0')
    --p;
  if (p == dot + 1)
    --p;
  return p;
}

static int printflonum(FILE *fp, long double x, int conv, int width, int prec, bool sign,
                       bool leftalign, char padding, bool alt) {
  char body[400];   // sign + up to 18 digits + '.' + at most 300 decimals + exponent
  char *p = body;
  bool upper = conv == 'F' || conv == 'E' || conv == 'G';
  bool neg = signbit(x);
  if (neg)
    x = -x;
  if (neg)
    *p++ = '-';
  else if (sign)
    *p++ = '+';
  char *digits = p;
  if (!isfinite(x)) {
    const char *s = isnan(x) ? (upper ? "NAN" : "nan") : (upper ? "INF" : "inf");
    while (*s != '\0')
      *p++ = *s++;
    padding = ' ';
  } else if (conv == 'e' || conv == 'E') {
    p = put_scientific(p, x, prec < 0 ? 6 : prec, alt, upper, NULL);
  } else if (conv == 'g' || conv == 'G') {
    int P = prec < 0 ? 6 : prec == 0 ? 1 : prec;
    int e = 0;
    char probe[400];
    if (x != 0)
      put_scientific(probe, x, P - 1, false, upper, &e);
    if (e < -4 || e >= P || x >= 1e18) {   // put_fixed needs x < 1e18
      p = put_scientific(p, x, P - 1, alt, upper, NULL);
      if (!alt) {
        // Strip zeros from the mantissa only.
        char *ech = p;
        while (ech > digits && *ech != 'e' && *ech != 'E')
          --ech;
        char tail[8];
        int tn = (int)(p - ech);
        for (int i = 0; i < tn; ++i)
          tail[i] = ech[i];
        p = strip_zeros(digits, ech);
        for (int i = 0; i < tn; ++i)
          *p++ = tail[i];
      }
    } else {
      p = put_fixed(p, x, P - 1 - e, alt);
      if (!alt)
        p = strip_zeros(digits, p);
    }
  } else if (x >= 1e18) {
    p = put_scientific(p, x, prec < 0 ? 6 : prec, alt, upper, NULL);   // too big for the fixed path
  } else {
    p = put_fixed(p, x, prec < 0 ? 6 : prec, alt);
  }

  int len = (int)(p - body);
  int pad = width > len ? width - len : 0;
  if (leftalign) {
    putnstr(fp, len, body);
    putpadding(fp, pad, ' ');
  } else if (padding == '0') {
    putnstr(fp, (int)(digits - body), body);   // the sign goes before the zeros
    putpadding(fp, pad, '0');
    putnstr(fp, (int)(p - digits), digits);
  } else {
    putpadding(fp, pad, ' ');
    putnstr(fp, len, body);
  }
  return len + pad;
}
#endif

struct printf_info {
  wchar_t spec;  // Format letter
  wchar_t pad;   // Padding
  int width;
  int prec;      // Precision
  unsigned char left;      // -n
  unsigned char showsign;  // +
  unsigned char alt;       // #
  unsigned char nlong;
};

typedef int (*printf_function)(FILE *stream, const struct printf_info *info,
                               const void *const *args);

int fmt_d(FILE *stream, const struct printf_info *info, const void *const *args) {
  long long x;
  switch (info->nlong) {
  case 0:  x = *(int*)args[0]; break;
  case 1:  x = *(long*)args[0]; break;
  default: x = *(long long*)args[0]; break;  // case 2:
  }

  char buf[PRINTF_BUFSIZ];
#define bufend  (buf + sizeof(buf))

  bool negative = x < 0;
  unsigned long long ux = negative ? -x : x;
  int order = info->width;
  int o = 0;
  if (negative || order > 0 || info->showsign)
    o += sprintsign(stream, negative, info->showsign, &order);
  char *p = snprintullong2(bufend, ux, 10, kHexDigits);
  wchar_t pad = info->pad;
  if (info->prec > order) {
    order = info->prec;
    pad = '0';
  }
  o += snprintstr(stream, p, order, info->prec, info->left, pad);
  return o;
#undef bufend
}

int fmt_u(FILE *stream, const struct printf_info *info, const void *const *args) {
  unsigned long long x;
  switch (info->nlong) {
  case 0:  x = *(unsigned int*)args[0]; break;
  case 1:  x = *(unsigned long*)args[0]; break;
  default: x = *(unsigned long long*)args[0]; break;  // case 2:
  }

  char buf[PRINTF_BUFSIZ];
#define bufend  (buf + sizeof(buf))

  char *p = snprintullong2(bufend, x, 10, kHexDigits);
  if (info->showsign)
    *(--p) = '+';
  return snprintstr(stream, p, info->width, info->prec, info->left, info->pad);
#undef bufend
}

int fmt_x(FILE *stream, const struct printf_info *info, const void *const *args) {
  unsigned long long x;
  switch (info->nlong) {
  case 0:  x = *(unsigned int*)args[0]; break;
  case 1:  x = *(unsigned long*)args[0]; break;
  default: x = *(unsigned long long*)args[0]; break;  // case 2:
  }

  const char *digits = info->spec == 'x' ? kHexDigits : kUpperHexDigits;
  int base = info->spec == 'o' ? 8 : 16;
  return snprintullong(stream, x, base, digits, info->width, info->pad);
}
#define fmt_X  fmt_x

int fmt_p(FILE *stream, const struct printf_info *info, const void *const *args) {
  void *x = *(void**)args[0];

  char buf[PRINTF_BUFSIZ];
#define bufend  (buf + sizeof(buf))

  char *p = snprintullong2(bufend, (uintptr_t)x, 16, kHexDigits);
  p -= 2;
  p[0] = '0';
  p[1] = 'x';
  return snprintstr(stream, p, info->width, info->prec, info->left, info->pad);
#undef bufend
}

int fmt_s(FILE *stream, const struct printf_info *info, const void *const *args) {
  const char *s = (const char*)args[0];
  return snprintstr(stream, s, info->width, info->prec, info->left, ' ');
}

int fmt_c(FILE *stream, const struct printf_info *info, const void *const *args) {
  (void)info;
  int c = *(int*)args[0];
  _fputc(c, stream);
  return 1;
}

int fmt_percent(FILE *stream, const struct printf_info *info, const void *const *args) {
  (void)info;
  (void)args;
  _fputc('%', stream);
  return 1;
}

#ifndef __NO_FLONUM
int fmt_g(FILE *stream, const struct printf_info *info, const void *const *args) {
  long double x;
  switch (info->nlong) {
  case 0:  x = *(double*)args[0]; break;
  default: x = *(long double*)args[0]; break;
  }
  return printflonum(stream, x, info->spec, info->width, info->prec, info->showsign, info->left,
                     info->pad, info->alt);
}
#define fmt_f  fmt_g
#endif

static printf_function table[('z' + 1) - 'A'] = {
  ['d' - 'A'] = fmt_d,
  ['i' - 'A'] = fmt_d,
  ['u' - 'A'] = fmt_u,
  ['x' - 'A'] = fmt_x,
  ['X' - 'A'] = fmt_X,
  ['o' - 'A'] = fmt_x,
  ['p' - 'A'] = fmt_p,
  ['s' - 'A'] = fmt_s,
  ['c' - 'A'] = fmt_c,
  // ['%' - 'A'] = fmt_percent,
#ifndef __NO_FLONUM
  ['f' - 'A'] = fmt_f,
  ['g' - 'A'] = fmt_g,
#endif
};

int vfprintf(FILE *fp, const char *fmt_, va_list ap) {
  (void)table;

  char buf[PRINTF_BUFSIZ];
#define bufend  (buf + sizeof(buf))
  STATIC_ASSERT(sizeof(buf) >= (sizeof(long long) * CHAR_BIT + 2) / 3);

  const unsigned char *fmt = (const unsigned char*)fmt_;
  int c, i;
  int o;

  for (i = o = 0; fmt[i] != '\0'; i++) {
    c = fmt[i];
    if (c != '%') {
      _fputc(c, fp);
      ++o;
      continue;
    }

    bool sizez = false;
    // Handle '%'
    struct printf_info info;
    info.pad = ' ';
    info.width = 0;
    info.prec = -1;
    info.left = false;
    info.showsign = false;
    info.alt = false;
    info.nlong = 0;

    c = fmt[++i];

    for (;;) {
      if (c == '+') info.showsign = true;
      else if (c == '-') info.left = true;
      else if (c == '#') info.alt = true;
      else break;
      c = fmt[++i];
    }
    if (c == '0') {
      info.pad = '0';
      c = fmt[++i];
    }
    if (c >= '1' && c <= '9') {
      int width = c - '0';
      while (c = fmt[++i], c >= '0' && c <= '9')
        width = width * 10 + (c - '0');
      info.width = width;
    } else if (c == '*') {
      info.width = va_arg(ap, int);
      c = fmt[++i];
    }
    if (c == '.') {
      info.prec = 0;
      c = fmt[++i];
      if (isdigit(c)) {
        int prec = 0;
        do {
          prec = prec * 10 + (c - '0');
        } while (isdigit(c = fmt[++i]));
        info.prec = prec;
      } else if (c == '*') {
        info.prec = va_arg(ap, int);
        c = fmt[++i];
      }
    }

    if (tolower(c) == 'l') {
      info.nlong = 1;
      c = fmt[++i];
      if (tolower(c) == 'l') {
        info.nlong = 2;
        c = fmt[++i];
      }
    } else if (c == 'z') {
      sizez = true;
      c = fmt[++i];
    }

    info.spec = c;
    switch (c) {
    case 'd': case 'i':
      {
        void *args[1];
        union {
          int i;
          long l;
          long long ll;
        } x;
        if (sizez) {
          x.l = va_arg(ap, ssize_t);
          info.nlong = 1;
          args[0] = &x.l;
        } else {
          switch (info.nlong) {
          case 0:   x.i = va_arg(ap, int); args[0] = &x.i; break;
          case 1:   x.l = va_arg(ap, long); args[0] = &x.l; break;
          default:  x.ll = va_arg(ap, long long); args[0] = &x.ll; break;  // case 2:
          }
        }
        o += fmt_d(fp, &info, (const void**)args);
      }
      break;
    case 'u':
      {
        void *args[1];
        union {
          unsigned int i;
          unsigned long l;
          unsigned long long ll;
        } x;
        if (sizez) {
          x.l = va_arg(ap, size_t);
          info.nlong = 1;
          args[0] = &x.l;
        } else {
          switch (info.nlong) {
          case 0:   x.i = va_arg(ap, unsigned int); args[0] = &x.i; break;
          case 1:   x.l = va_arg(ap, unsigned long); args[0] = &x.l; break;
          default:  x.ll = va_arg(ap, unsigned long long); args[0] = &x.ll; break;  // case 2:
          }
        }
        o += fmt_u(fp, &info, (const void**)args);
      }
      break;
    case 'x': case 'X': case 'o':
      {
        void *args[1];
        union {
          unsigned int i;
          unsigned long l;
          unsigned long long ll;
        } x;
        if (sizez) {
          x.l = va_arg(ap, size_t);
          info.nlong = 1;
          args[0] = &x.l;
        } else {
          switch (info.nlong) {
          case 0:   x.i = va_arg(ap, unsigned int); args[0] = &x.i; break;
          case 1:   x.l = va_arg(ap, unsigned long); args[0] = &x.l; break;
          default:  x.ll = va_arg(ap, unsigned long long); args[0] = &x.ll; break;  // case 2:
          }
        }
        o += fmt_x(fp, &info, (const void**)args);
      }
      break;
    case 'p':
      {
        void *ptr = va_arg(ap, void*);
        void *args[1];
        args[0] = &ptr;
        o += fmt_p(fp, &info, (const void**)args);
      }
      break;
    case 's':
      {
        const char *s = va_arg(ap, const char*);
        if (s == NULL)
          s = "(null)";
        void *args[1];
        args[0] = (void*)s;
        o += fmt_s(fp, &info, (const void**)args);
      }
      break;
    case 'c':
      {
        int c = va_arg(ap, unsigned int);
        void *args[1];
        args[0] = &c;
        o += fmt_c(fp, &info, (const void**)args);
      }
      break;
    // case '%':
    //   o += fmt_percent(fp, &info, NULL);
    //   break;
#ifndef __NO_FLONUM
    case 'f': case 'F': case 'e': case 'E': case 'g': case 'G':
      {
        void *args[1];
        union {
          double d;
          long double ld;
        } x;
        switch (info.nlong) {
        case 0:   x.d = va_arg(ap, double); args[0] = &x.d; break;
        default:  x.ld = va_arg(ap, long double); args[0] = &x.ld; break;
        }
        o += fmt_f(fp, &info, (const void**)args);
      }
      break;
#endif
    default:
      _fputc('%', fp);
      ++o;
      if (c != '%') {
        // Unknown % sequence.  Print it to draw attention.
        if (c != '\0') {
          _fputc(c, fp);
          ++o;
        }
      }
      break;
    }
  }

  return o;
}
