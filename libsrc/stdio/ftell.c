#include "stdio.h"

#include "./_file.h"

long ftell(FILE *fp) {
  off_t o = 0;
  if ((fp->iof->seek)(fp, &o, SEEK_CUR) < 0)
    return -1;
  off_t pos = o + (off_t)fp->wp - (off_t)(fp->rs - fp->rp);
  if (fp->unget_char != EOF)
    --pos;
  return pos < 0 ? -1 : pos;
}
