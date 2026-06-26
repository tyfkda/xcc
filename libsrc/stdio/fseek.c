#include "stdio.h"

#include "./_file.h"

int fseek(FILE *fp, long offset, int origin) {
  if (fflush(fp) != 0)
    return -1;
  off_t o = offset;
  if (origin == SEEK_CUR) {
    o -= (off_t)(fp->rs - fp->rp);
    if (fp->unget_char != EOF)
      --o;
  }
  if ((fp->iof->seek)(fp, &o, origin) == -1)
    return -1;
  fp->flag &= ~FF_EOF;
  fp->rp = fp->rs = 0;
  fp->unget_char = EOF;
  return 0;
}
