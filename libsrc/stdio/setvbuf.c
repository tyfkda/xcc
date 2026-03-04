#include "stdio.h"

#include "errno.h"
#include "stdlib.h"  // malloc, free

#include "_file.h"

static void free_alloc_buf(FILE *fp) {
  if (fp->flag & FF_ALLOC_BUF) {
    free(fp->rbuf != NULL ? fp->rbuf : fp->wbuf);
    fp->flag &= ~FF_ALLOC_BUF;
  }
}

int setvbuf(FILE *fp, char *buf, int mode, size_t size) {
  if (fp == NULL) {
    errno = EINVAL;
    return -1;
  }

  int bufflag = 0;
  switch (mode) {
  case _IOFBF:  bufflag = FF_BUF_FULL; break;
  case _IOLBF:  bufflag = FF_BUF_LINE; break;
  case _IONBF:  break;
  default:
    errno = EINVAL;
    return -1;
  }

  if (fp->fd < 0)
    return 0;

  if (fp->wp > 0 && (*fp->flush)(fp) != 0)
    return -1;

  int flag = fp->flag;
  if (mode == _IONBF) {
    free_alloc_buf(fp);
    fp->rbuf = fp->wbuf = NULL;
    fp->rcapa = fp->wcapa = 0;
  } else if (buf != NULL) {
    if (size == 0) {
      errno = EINVAL;
      return -1;
    }
    free_alloc_buf(fp);
    fp->rbuf = (flag & FF_READ) ? (unsigned char*)buf : NULL;
    fp->rcapa = (flag & FF_READ) ? size : 0;
    fp->wbuf = (flag & FF_WRITE) ? (unsigned char*)buf : NULL;
    fp->wcapa = (flag & FF_WRITE) ? size : 0;
  } else {
    if (size == 0)
      size = BUFSIZ;
    size_t alloc_size = 0;
    if (flag & FF_READ)
      alloc_size += size;
    if (flag & FF_WRITE)
      alloc_size += size;

    unsigned char *newbuf = NULL;
    if (alloc_size > 0) {
      newbuf = malloc(alloc_size);
      if (newbuf == NULL) {
        errno = ENOMEM;
        return -1;
      }
    }
    free_alloc_buf(fp);
    unsigned char *p = newbuf;
    if (flag & FF_READ) {
      fp->rbuf = p;
      fp->rcapa = size;
      p += size;
    } else {
      fp->rbuf = NULL;
      fp->rcapa = 0;
    }
    if (flag & FF_WRITE) {
      fp->wbuf = p;
      fp->wcapa = size;
    } else {
      fp->wbuf = NULL;
      fp->wcapa = 0;
    }
    if (newbuf != NULL)
      fp->flag |= FF_ALLOC_BUF;
  }

  fp->rp = fp->rs = fp->wp = 0;
  fp->unget_char = EOF;
  fp->flag = (fp->flag & ~FF_BUF_MASK) | bufflag;

  return 0;
}
