#include "stdio.h"

#include "./_file.h"

int ungetc(int c, FILE *fp) {
  if (c == EOF || !(fp->flag & FF_READ))
    return EOF;
  unsigned char uc = c;
  fp->unget_char = uc;
  fp->flag &= ~FF_EOF;
  return uc;
}
