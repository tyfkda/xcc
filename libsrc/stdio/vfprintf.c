#include "stdio.h"
#include "printf.h"

#include "ctype.h"
#include "errno.h"
#include "limits.h"
#include "stdarg.h"
#include "stdbool.h"
#include "stdint.h"  // uintptr_t
#include "string.h"
#include "sys/types.h"

#include "_file.h"  // _fputc

#define PRINTF_BUFSIZ  (32)
#define MAX_PRINTF_ARGS  (8)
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
  if (suborder >= 0)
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

static int fmt_d(FILE *stream, const struct printf_info *info, const void *const *args) {
  long long x;
  if (info->is_long_double)
    x = *(const long long*)args[0];
  else if (info->is_long)
    x = *(const long*)args[0];
  else if (info->is_short)
    x = (short)*(const int*)args[0];
  else if (info->is_char)
    x = (signed char)*(const int*)args[0];
  else
    x = *(const int*)args[0];

  char buf[PRINTF_BUFSIZ];
#define bufend  (buf + sizeof(buf))
  STATIC_ASSERT(sizeof(buf) >= (sizeof(long long) * CHAR_BIT + 2) / 3);

  bool negative = x < 0;
  unsigned long long ux = negative ? -(unsigned long long)x : (unsigned long long)x;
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
  o += snprintstr(stream, p, order, -1, info->left, pad);
  return o;
#undef bufend
}

static unsigned long long read_unsigned_arg(const struct printf_info *info,
                                            const void *const *args) {
  if (info->is_long_double)
    return *(const unsigned long long*)args[0];
  if (info->is_long)
    return *(const unsigned long*)args[0];
  if (info->is_short)
    return (unsigned short)*(const unsigned int*)args[0];
  if (info->is_char)
    return (unsigned char)*(const unsigned int*)args[0];
  return *(const unsigned int*)args[0];
}

static int fmt_u(FILE *stream, const struct printf_info *info, const void *const *args) {
  unsigned long long x = read_unsigned_arg(info, args);

  char buf[PRINTF_BUFSIZ];
#define bufend  (buf + sizeof(buf))

  char *p = snprintullong2(bufend, x, 10, kHexDigits);
  if (info->showsign)
    *(--p) = '+';
  return snprintstr(stream, p, info->width, -1, info->left, info->pad);
#undef bufend
}

static int fmt_x(FILE *stream, const struct printf_info *info, const void *const *args) {
  unsigned long long x = read_unsigned_arg(info, args);

  const char *digits = info->spec == 'X' ? kUpperHexDigits : kHexDigits;
  int base = info->spec == 'o' ? 8 : 16;
  return snprintullong(stream, x, base, digits, info->width, info->pad);
}

static int fmt_p(FILE *stream, const struct printf_info *info, const void *const *args) {
  void *x = *(void *const *)args[0];

  char buf[PRINTF_BUFSIZ];
#define bufend  (buf + sizeof(buf))

  char *p = snprintullong2(bufend, (uintptr_t)x, 16, kHexDigits);
  p -= 2;
  p[0] = '0';
  p[1] = 'x';
  return snprintstr(stream, p, info->width, -1, info->left, info->pad);
#undef bufend
}

static int fmt_s(FILE *stream, const struct printf_info *info, const void *const *args) {
  const char *s = *(const char *const *)args[0];
  if (s == NULL)
    s = "(null)";
  return snprintstr(stream, s, info->width, info->prec, info->left, ' ');
}

static int fmt_c(FILE *stream, const struct printf_info *info, const void *const *args) {
  (void)info;
  int c = *(const int*)args[0];
  _fputc(c, stream);
  return 1;
}

static int fmt_percent(FILE *stream, const struct printf_info *info, const void *const *args) {
  (void)info;
  (void)args;
  _fputc('%', stream);
  return 1;
}

#ifndef __NO_FLONUM
static int fmt_f(FILE *stream, const struct printf_info *info, const void *const *args) {
  long double x = info->is_long_double ? *(const long double*)args[0] : *(const double*)args[0];
  return printflonum(stream, x, info->spec, info->width, info->prec, info->showsign, info->left,
                     info->pad, info->alt);
}
#endif

static int arginfo_none(const struct printf_info *info, size_t n, int *argtypes) {
  (void)info;
  (void)n;
  (void)argtypes;
  return 0;
}

static int arginfo_int(const struct printf_info *info, size_t n, int *argtypes) {
  if (n > 0) {
    int type = PA_INT;
    if (info->is_long_double)
      type |= PA_FLAG_LONG_LONG;
    else if (info->is_long)
      type |= PA_FLAG_LONG;
    else if (info->is_short)
      type |= PA_FLAG_SHORT;
    argtypes[0] = type;
  }
  return 1;
}

static int arginfo_ptr(const struct printf_info *info, size_t n, int *argtypes) {
  (void)info;
  if (n > 0)
    argtypes[0] = PA_POINTER;
  return 1;
}

static int arginfo_str(const struct printf_info *info, size_t n, int *argtypes) {
  (void)info;
  if (n > 0)
    argtypes[0] = PA_STRING;
  return 1;
}

static int arginfo_char(const struct printf_info *info, size_t n, int *argtypes) {
  (void)info;
  if (n > 0)
    argtypes[0] = PA_CHAR;
  return 1;
}

#ifndef __NO_FLONUM
static int arginfo_double(const struct printf_info *info, size_t n, int *argtypes) {
  if (n > 0) {
    int type = PA_DOUBLE;
    if (info->is_long_double)
      type |= PA_FLAG_LONG_DOUBLE;
    argtypes[0] = type;
  }
  return 1;
}
#endif

typedef struct {
  printf_function *func;
  printf_arginfo_function *arginfo;
  printf_arginfo_size_function *arginfo_size;
} PrintfSpec;

static PrintfSpec table[128] = {
  ['d'] = {fmt_d, arginfo_int, NULL},
  ['i'] = {fmt_d, arginfo_int, NULL},
  ['u'] = {fmt_u, arginfo_int, NULL},
  ['x'] = {fmt_x, arginfo_int, NULL},
  ['X'] = {fmt_x, arginfo_int, NULL},
  ['o'] = {fmt_x, arginfo_int, NULL},
  ['p'] = {fmt_p, arginfo_ptr, NULL},
  ['s'] = {fmt_s, arginfo_str, NULL},
  ['c'] = {fmt_c, arginfo_char, NULL},
  ['%'] = {fmt_percent, arginfo_none, NULL},
#ifndef __NO_FLONUM
  ['f'] = {fmt_f, arginfo_double, NULL},
  ['F'] = {fmt_f, arginfo_double, NULL},
  ['e'] = {fmt_f, arginfo_double, NULL},
  ['E'] = {fmt_f, arginfo_double, NULL},
  ['g'] = {fmt_f, arginfo_double, NULL},
  ['G'] = {fmt_f, arginfo_double, NULL},
#endif
};

int register_printf_specifier(int spec, printf_function func,
                              printf_arginfo_size_function arginfo) {
  if (spec < 0 || spec >= (int)(sizeof(table) / sizeof(*table))) {
    errno = EINVAL;
    return -1;
  }
  if (func == NULL) {
    table[spec].func = NULL;
    table[spec].arginfo = NULL;
    table[spec].arginfo_size = NULL;
  } else {
    table[spec].func = func;
    table[spec].arginfo = NULL;
    table[spec].arginfo_size = arginfo;
  }
  return 0;
}

int register_printf_function(int spec, printf_function func,
                             printf_arginfo_function arginfo) {
  if (spec < 0 || spec >= (int)(sizeof(table) / sizeof(*table))) {
    errno = EINVAL;
    return -1;
  }
  if (func == NULL) {
    table[spec].func = NULL;
    table[spec].arginfo = NULL;
    table[spec].arginfo_size = NULL;
  } else {
    table[spec].func = func;
    table[spec].arginfo = arginfo;
    table[spec].arginfo_size = NULL;
  }
  return 0;
}

typedef union {
  int i;
  long l;
  long long ll;
  wchar_t wc;
  void *p;
  const char *s;
  const wchar_t *ws;
#ifndef __NO_FLONUM
  double d;
  long double ld;
#endif
} PrintfArg;

int vfprintf(FILE *fp, const char *fmt_, va_list ap) {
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

    // Handle '%'
    struct printf_info info;
    memset(&info, 0, sizeof(info));
    info.pad = ' ';
    info.prec = -1;

    c = fmt[++i];

    for (;;) {
      if (c == '+') info.showsign = true;
      else if (c == '-') info.left = true;
      else if (c == '#') info.alt = true;
      else if (c == ' ') info.space = true;
      else if (c == '0') info.pad = '0';
      else if (c == '\'') info.group = true;
      else break;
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

    if (c == 'l') {
      c = fmt[++i];
      if (c == 'l') {
        info.is_long_double = true;
        c = fmt[++i];
      } else {
        info.is_long = true;
      }
    } else if (c == 'L') {
      info.is_long_double = true;
      c = fmt[++i];
    } else if (c == 'h') {
      c = fmt[++i];
      if (c == 'h') {
        info.is_char = true;
        c = fmt[++i];
      } else {
        info.is_short = true;
      }
    } else if (c == 'z') {
      if (sizeof(size_t) == sizeof(long))
        info.is_long = true;
      else if (sizeof(size_t) == sizeof(long long))
        info.is_long_double = true;
      c = fmt[++i];
    }

    info.spec = c;
    PrintfSpec *spec = (c >= 0 && c < (int)(sizeof(table) / sizeof(*table))) ? &table[c] : NULL;
    if (spec != NULL && spec->func != NULL) {
      int argtypes[MAX_PRINTF_ARGS];
      int argsizes[MAX_PRINTF_ARGS];
      int nargs = 0;
      if (spec->arginfo_size != NULL) {
        nargs = spec->arginfo_size(&info, MAX_PRINTF_ARGS, argtypes, argsizes);
      } else if (spec->arginfo != NULL) {
        nargs = spec->arginfo(&info, MAX_PRINTF_ARGS, argtypes);
      }

      if (nargs < 0 || nargs > MAX_PRINTF_ARGS)
        return -1;

      PrintfArg argvals[MAX_PRINTF_ARGS];
      const void *args[MAX_PRINTF_ARGS];
      for (int j = 0; j < nargs; ++j) {
        int type = argtypes[j];
        if ((type & PA_FLAG_PTR) != 0) {
          argvals[j].p = va_arg(ap, void*);
          args[j] = &argvals[j].p;
          continue;
        }
        switch (type & ~PA_FLAG_MASK) {
        case PA_INT:
          if (type & PA_FLAG_LONG_LONG) {
            argvals[j].ll = va_arg(ap, long long);
            args[j] = &argvals[j].ll;
          } else if (type & PA_FLAG_LONG) {
            argvals[j].l = va_arg(ap, long);
            args[j] = &argvals[j].l;
          } else {
            argvals[j].i = va_arg(ap, int);
            args[j] = &argvals[j].i;
          }
          break;
        case PA_CHAR:
          argvals[j].i = va_arg(ap, int);
          args[j] = &argvals[j].i;
          break;
        case PA_WCHAR:
          argvals[j].wc = va_arg(ap, wchar_t);
          args[j] = &argvals[j].wc;
          break;
        case PA_STRING:
          argvals[j].s = va_arg(ap, const char*);
          args[j] = &argvals[j].s;
          break;
        case PA_WSTRING:
          argvals[j].ws = va_arg(ap, const wchar_t*);
          args[j] = &argvals[j].ws;
          break;
        case PA_POINTER:
          argvals[j].p = va_arg(ap, void*);
          args[j] = &argvals[j].p;
          break;
#ifndef __NO_FLONUM
        case PA_FLOAT:
        case PA_DOUBLE:
          if (type & PA_FLAG_LONG_DOUBLE) {
            argvals[j].ld = va_arg(ap, long double);
            args[j] = &argvals[j].ld;
          } else {
            argvals[j].d = va_arg(ap, double);
            args[j] = &argvals[j].d;
          }
          break;
#endif
        default:
          argvals[j].p = va_arg(ap, void*);
          args[j] = &argvals[j].p;
          break;
        }
      }

      int r = spec->func(fp, &info, args);
      if (r < 0)
        return -1;
      o += r;
      continue;
    }

    // Unknown % sequence.  Print it to draw attention.
    _fputc('%', fp);
    ++o;
    if (c == '\0')
      break;
    _fputc(c, fp);
    ++o;
  }

  return o;
}
