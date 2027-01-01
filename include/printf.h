#pragma once

#include <stddef.h>
#include <stdio.h>
#include <wchar.h>

struct printf_info {
  int prec;                      // Precision (-1 if not specified)
  int width;                     // Width
  wchar_t spec;                  // Format letter
  unsigned char is_long_double;  // L or ll flag
  unsigned char is_short;        // h flag
  unsigned char is_long;         // l flag
  unsigned char alt;             // # flag
  unsigned char space;           // Space flag
  unsigned char left;            // - flag
  unsigned char showsign;        // + flag
  unsigned char group;           // ' flag
  unsigned char extra;           // For special use
  unsigned char is_char;         // hh flag
  unsigned char wide;            // Nonzero for wide character streams
  unsigned char i18n;            // I flag
  wchar_t pad;                   // Padding character
};

typedef int printf_function(FILE *stream, const struct printf_info *info,
                            const void *const *args);
typedef int printf_arginfo_size_function(const struct printf_info *info,
                                         size_t n, int *argtypes, int *size);
typedef int printf_arginfo_function(const struct printf_info *info,
                                    size_t n, int *argtypes);

int register_printf_specifier(int spec, printf_function func,
                              printf_arginfo_size_function arginfo);
int register_printf_function(int spec, printf_function func,
                             printf_arginfo_function arginfo);

enum {
  PA_INT,       // int
  PA_CHAR,      // int, cast to char
  PA_WCHAR,     // wide char
  PA_STRING,    // const char *, a '\0'-terminated string
  PA_WSTRING,   // const wchar_t *, wide character string
  PA_POINTER,   // void *
  PA_FLOAT,     // float
  PA_DOUBLE,    // double
  PA_LAST
};

#define PA_FLAG_MASK         (0xff00)
#define PA_FLAG_LONG_LONG    (1 << 8)
#define PA_FLAG_LONG_DOUBLE  PA_FLAG_LONG_LONG
#define PA_FLAG_LONG         (1 << 9)
#define PA_FLAG_SHORT        (1 << 10)
#define PA_FLAG_PTR          (1 << 11)
