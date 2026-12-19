#include "stdio.h"
#include "stdarg.h"
#include "stdlib.h"  // calloc
#include "string.h"

#include "_file.h"

extern void _fmemopen2(void *buf, size_t size, const char *mode, FILE *fp);

int vsscanf(const char *restrict buffer, const char *restrict format, va_list ap) {
  // Not `fmemopen`, because it fails for size 0 and an empty buffer has to be read as EOF.
  FILE *fp = calloc(1, sizeof(*fp));
  int result = 0;
  if (fp != NULL) {
    _fmemopen2((void*)buffer, strlen(buffer), "r", fp);
    result = vfscanf(fp, format, ap);
    fclose(fp);
  }
  return result;
}
