#include "stdio.h"

#include "./_file.h"

size_t fread(void *buffer, size_t size, size_t count, FILE *fp) {
  if (!(fp->flag & FF_READ) || size == 0 || count == 0)
    return 0;
  size_t total = size * count;
  char *p = buffer;
  size_t got = 0;
  if (fp->unget_char != EOF) {
    *p++ = fp->unget_char;
    fp->unget_char = EOF;
    got = 1;
    if (--total == 0)
      return 1 / size;
  }
  ssize_t result = (fp->iof->read)(fp, p, total);
  if (result > 0)
    got += result;
  return got / size;
}
