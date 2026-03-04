#pragma once

#include <stdarg.h>
#include <stddef.h>
#include <sys/types.h>  // ssize_t

#define EOF  (-1)
#define BUFSIZ  (512)

enum {
  SEEK_SET,  // 0
  SEEK_CUR,  // 1
  SEEK_END,  // 2
};

#define _IOFBF  (0)  // Full buffering.
#define _IOLBF  (1)  // Line buffering.
#define _IONBF  (2)  // No buffering.

typedef struct FILE FILE;

#ifdef __APPLE__
extern FILE *__stdinp;
extern FILE *__stdoutp;
extern FILE *__stderrp;
#define stdin   __stdinp
#define stdout  __stdoutp
#define stderr  __stderrp

#elif defined(__riscv)

// Must match with newlib
struct _reent
{
  int _errno;

  struct FILE *_stdin, *_stdout, *_stderr;
};

extern struct _reent *_impure_ptr;

#define stdin   (_impure_ptr->_stdin)
#define stdout  (_impure_ptr->_stdout)
#define stderr  (_impure_ptr->_stderr)

#else
extern FILE *stdin;
extern FILE *stdout;
extern FILE *stderr;
#endif

FILE *fopen(const char *fileName, const char *mode);
FILE *fdopen(int fd, const char *mode);
int fclose(FILE *fp);
size_t fwrite(const void *buffer, size_t size, size_t count, FILE *fp);
size_t fread(void *buffer, size_t size, size_t count, FILE *fp);
int fflush(FILE *fp);
int fseek(FILE *fp, long offset, int origin);
long ftell(FILE *fp);
int feof(FILE *fp);
int rename(const char *oldpath, const char *newpath);
int remove(const char *fn);

int fgetc(FILE *fp);
int fputc(int c, FILE *fp);
char *fgets(char *s, int n, FILE *fp);
int fputs(const char *s, FILE *fp);
int puts(const char *s);
int ungetc(int c, FILE *fp);

#define getc(fp)     fgetc(fp)
#define getchar()    fgetc(stdin)
#define putc(c, fp)  fputc(c, fp)
#define putchar(c)   fputc(c, stdout)

int fprintf(FILE *fp, const char *fmt, ...);
int printf(const char *fmt, ...);
int sprintf(char *out, const char *fmt, ...);
int snprintf(char *, size_t n, const char *, ...);
int vprintf(const char *fmt, va_list ap);
int vsprintf(char *buf, const char *fmt, va_list ap);
int vfprintf(FILE *fp, const char *fmt, va_list ap);
int vsnprintf(char *out, size_t n, const char *fmt_, va_list ap);

int scanf(const char *restrict format, ...);
int fscanf(FILE *restrict fp, const char *restrict format, ...);
int vfscanf(FILE *restrict fp, const char *restrict format, va_list ap);
int sscanf(const char *restrict buffer, const char *restrict format, ...);
int vsscanf(const char *restrict buffer, const char *restrict format, va_list ap);

void setbuf(FILE *fp, char *buf);
int setvbuf(FILE *fp, char *buf, int mode, size_t size);

void perror(const char*);

int fileno(FILE *fp);
FILE *tmpfile(void);

ssize_t getline(char **lineptr, size_t *n, FILE *stream);

FILE *fmemopen(void *buf, size_t size, const char *mode);
FILE *open_memstream(char **ptr, size_t *sizeloc);

#if !defined(__wasm)
int renameat(int olddirfd, const char *oldpath, int newdirfd, const char *newpath);
#endif
