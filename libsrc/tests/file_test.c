#include <errno.h>
#include <stdio.h>
#include <sys/stat.h>
#include <unistd.h>

#include <string.h>

#include "../../tests/xtest.h"

TEST(basic_access) {
  const char fn[] = "tmp_file_test.txt";
  const char data[] = "The quick brown fox jumps over the lazy dog";
  const size_t datasize = sizeof(data) - 1;  // Exclude \0.
  char buf[256];

  // fwrite
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(datasize, fwrite(data, 1, datasize, fp));
    EXPECT_EQ(0, fclose(fp));
  }

  // fread
  fp = fopen(fn, "r");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(datasize, fread(buf, 1, sizeof(buf), fp));
    EXPECT_EQ(0, memcmp(buf, data, datasize));

    // feof
    EXPECT_TRUE(feof(fp));

    // fseek: from current position.
    EXPECT_EQ(0, fseek(fp, -22, SEEK_CUR));
    // ftell
    EXPECT_EQ(datasize - 22, ftell(fp));
    EXPECT_FALSE(feof(fp));

    // fseek: to the end.
    EXPECT_EQ(0, fseek(fp, 0, SEEK_END));
    EXPECT_EQ(datasize, ftell(fp));

    EXPECT_EQ(0, fclose(fp));
  }

  // mkdir
  {
    const char dn[] = "tmp_ddd";
    if (EXPECT_EQ(0, mkdir(dn, 0755))) {
      // chdir
      if (EXPECT_EQ(0, chdir(dn))) {
        const char parent_fn[] = "../tmp_file_test.txt";
        FILE *fp2 = fopen(parent_fn, "r");
        if (EXPECT_NOT_NULL(fp2)) {
          fclose(fp2);
        }

        EXPECT_EQ(0, chdir(".."));
      }

      // rmdir
      EXPECT_EQ(0, rmdir(dn));
    }
  }

  // remove
  EXPECT_EQ(0, remove(fn));
}

TEST(append) {
  const char fn[] = "tmp_append_test.txt";
  char buf[16];

  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    fputs("abc", fp);
    EXPECT_EQ(0, fclose(fp));
  }

  // "a" must write at the end of the file, not overwrite from the beginning.
  fp = fopen(fn, "a");
  if (EXPECT_NOT_NULL(fp)) {
    fputs("def", fp);
    EXPECT_EQ(0, fclose(fp));
  }

  fp = fopen(fn, "r");
  if (EXPECT_NOT_NULL(fp)) {
    size_t n = fread(buf, 1, sizeof(buf), fp);
    EXPECT_EQ(6, n);
    EXPECT_EQ(0, memcmp(buf, "abcdef", 6));
    EXPECT_EQ(0, fclose(fp));
  }

  EXPECT_EQ(0, remove(fn));
}

TEST(stat) {
  // Test regular file.
  const char fn[] = "tmp_stat.txt";
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    fprintf(fp, "Dummy\n");
    fclose(fp);

    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_TRUE(S_ISREG(st.st_mode));
      EXPECT_FALSE(S_ISDIR(st.st_mode));
    }

    remove(fn);
  }

  // Test directory.
  const char dn[] = "tests";
  {
    struct stat st;
    if (EXPECT_EQ(0, stat(dn, &st))) {
      EXPECT_TRUE(S_ISDIR(st.st_mode));
      EXPECT_FALSE(S_ISREG(st.st_mode));
    }
  }
}

TEST(ungetc) {
  static char buf[] = "12345";
  FILE *fp = fmemopen(buf, sizeof(buf) - 1, "r");
  if (EXPECT_NOT_NULL(fp)) {
    int c;
    EXPECT_EQ('1', fgetc(fp));
    EXPECT_EQ('2', c = fgetc(fp));
    EXPECT_EQ('2', ungetc(c, fp));
    EXPECT_EQ('2', fgetc(fp));

    for (int c2; (c2 = fgetc(fp)) != EOF; c = c2)
      ;
    EXPECT_EQ('5', c);
    EXPECT_TRUE(feof(fp));
    ungetc(c, fp);
    EXPECT_FALSE(feof(fp));
    EXPECT_EQ('5', fgetc(fp));

    fclose(fp);
  }
}

static void check_ungetc_fseek_ftell(FILE *fp) {
  // Initial position 0: ungetc at 0 makes ftell and fseek(0, SEEK_CUR) fail,
  // preserving the pushed-back character.
  EXPECT_EQ('X', ungetc('X', fp));
  EXPECT_EQ(-1, ftell(fp));
  EXPECT_EQ(-1, fseek(fp, 0, SEEK_CUR));
  EXPECT_EQ('X', fgetc(fp));
  EXPECT_EQ(0, ftell(fp));

  // Read two characters "ab" -> position 2.
  EXPECT_EQ('a', fgetc(fp));
  EXPECT_EQ('b', fgetc(fp));
  EXPECT_EQ(2, ftell(fp));

  // ungetc('X') -> ftell returns 1 without discarding 'X'.
  EXPECT_EQ('X', ungetc('X', fp));
  EXPECT_EQ(1, ftell(fp));
  EXPECT_EQ(1, ftell(fp));  // Repeated ftell must not corrupt state.
  EXPECT_EQ('X', fgetc(fp));
  EXPECT_EQ(2, ftell(fp));

  // ungetc('Y') + fseek(0, SEEK_CUR) -> discards 'Y' and positions at 1 ('b').
  EXPECT_EQ('Y', ungetc('Y', fp));
  EXPECT_EQ(1, ftell(fp));
  EXPECT_EQ(0, fseek(fp, 0, SEEK_CUR));
  EXPECT_EQ(1, ftell(fp));
  EXPECT_EQ('b', fgetc(fp));
  EXPECT_EQ(2, ftell(fp));

  // ungetc('Z') + fseek(1, SEEK_CUR) -> discards 'Z' and positions at 1 + 1 = 2 ('c').
  EXPECT_EQ('Z', ungetc('Z', fp));
  EXPECT_EQ(0, fseek(fp, 1, SEEK_CUR));
  EXPECT_EQ(2, ftell(fp));
  EXPECT_EQ('c', fgetc(fp));
  EXPECT_EQ(3, ftell(fp));

  // ungetc('W') + fread reads 'W' followed by remaining bytes.
  EXPECT_EQ('W', ungetc('W', fp));
  char tmp[4];
  EXPECT_EQ(3, fread(tmp, 1, 3, fp));
  EXPECT_EQ(0, memcmp(tmp, "Wde", 3));
  EXPECT_EQ(5, ftell(fp));

  // ungetc + fseek(SEEK_SET) discards pushed-back char.
  EXPECT_EQ('Q', ungetc('Q', fp));
  EXPECT_EQ(0, fseek(fp, 0, SEEK_SET));
  EXPECT_EQ(0, ftell(fp));
  EXPECT_EQ('a', fgetc(fp));

  // fseek(SEEK_CUR) with buffered unread data (for regular files) works accurately.
  EXPECT_EQ(0, fseek(fp, 2, SEEK_CUR));
  EXPECT_EQ(3, ftell(fp));
  EXPECT_EQ('d', fgetc(fp));

  // Read to EOF, ungetc(EOF) must fail and keep feof set.
  while (fgetc(fp) != EOF)
    ;
  EXPECT_TRUE(feof(fp));
  EXPECT_EQ(EOF, ungetc(EOF, fp));
  EXPECT_TRUE(feof(fp));

  // fseek(0, SEEK_CUR) clears EOF even when offset is 0.
  EXPECT_EQ(0, fseek(fp, 0, SEEK_CUR));
  EXPECT_FALSE(feof(fp));
}

TEST(ungetc_fseek_ftell) {
  // fmemopen stream
  {
    static char buf[] = "abcdefg";
    FILE *fp = fmemopen(buf, sizeof(buf) - 1, "r");
    if (EXPECT_NOT_NULL(fp)) {
      check_ungetc_fseek_ftell(fp);
      // Out-of-range seek must fail.
      EXPECT_EQ(-1, fseek(fp, -1, SEEK_SET));
      EXPECT_EQ(-1, fseek(fp, 1, SEEK_END));
      fclose(fp);
    }
  }

  // Regular file stream
  {
    const char fn[] = "tmp_ungetc_fseek.txt";
    FILE *fp = fopen(fn, "w");
    if (EXPECT_NOT_NULL(fp)) {
      EXPECT_EQ(7, fwrite("abcdefg", 1, 7, fp));
      EXPECT_EQ(0, fclose(fp));
    }
    fp = fopen(fn, "r");
    if (EXPECT_NOT_NULL(fp)) {
      check_ungetc_fseek_ftell(fp);
      EXPECT_EQ(0, fclose(fp));
    }
    EXPECT_EQ(0, remove(fn));
  }
}

TEST(fflush_null) {
  // fflush(NULL) must flush all output streams (C11 7.21.5.2p2).
  const char fn[] = "tmp_fflush_null.txt";
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    // No newline, so the data stays buffered until flushed.
    EXPECT_EQ(5, fwrite("hello", 1, 5, fp));
    EXPECT_EQ(0, fflush(NULL));
    // Data must have reached the file before fclose.
    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(5, st.st_size);
    }
    EXPECT_EQ(0, fclose(fp));
    EXPECT_EQ(0, remove(fn));
  }
  // No opened files: still succeeds.
  EXPECT_EQ(0, fflush(NULL));
}

TEST(setvbuf_unbuffered) {
  const char fn[] = "tmp_setvbuf_nbf.txt";
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(0, setvbuf(fp, NULL, _IONBF, 0));
    EXPECT_EQ(3, fwrite("abc", 1, 3, fp));
    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(3, st.st_size);
    }
    EXPECT_EQ('d', fputc('d', fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(4, st.st_size);
    }
    EXPECT_EQ(0, fclose(fp));
  }

  fp = fopen(fn, "r");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(0, setvbuf(fp, NULL, _IONBF, 0));
    char buf[8];
    EXPECT_EQ(2, fread(buf, 1, 2, fp));
    EXPECT_EQ(0, memcmp(buf, "ab", 2));
    EXPECT_EQ('c', fgetc(fp));
    EXPECT_EQ('d', fgetc(fp));
    EXPECT_EQ(EOF, fgetc(fp));
    EXPECT_EQ(0, fclose(fp));
  }

  EXPECT_EQ(0, remove(fn));
}

TEST(setvbuf_line_buffered) {
  const char fn[] = "tmp_setvbuf_lbf.txt";
  char ubuf[16];
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(0, setvbuf(fp, ubuf, _IOLBF, sizeof(ubuf)));

    // Without newline, data stays buffered.
    EXPECT_EQ(5, fwrite("hello", 1, 5, fp));
    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(0, st.st_size);
    }

    // Newline triggers flush.
    EXPECT_EQ('\n', fputc('\n', fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(6, st.st_size);
    }

    // Filling the buffer triggers flush even without newline.
    EXPECT_EQ(16, fwrite("0123456789abcdef", 1, 16, fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(22, st.st_size);
    }

    EXPECT_EQ(0, fclose(fp));
  }

  fp = fopen(fn, "r");
  if (EXPECT_NOT_NULL(fp)) {
    char buf[32];
    EXPECT_EQ(22, fread(buf, 1, sizeof(buf), fp));
    EXPECT_EQ(0, memcmp(buf, "hello\n0123456789abcdef", 22));
    EXPECT_EQ(0, fclose(fp));
  }

  EXPECT_EQ(0, remove(fn));
}

TEST(setvbuf_full_buffered) {
  const char fn[] = "tmp_setvbuf_fbf.txt";
  char ubuf[16];
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(0, setvbuf(fp, ubuf, _IOFBF, sizeof(ubuf)));

    // Newline does not trigger flush in full buffering mode.
    EXPECT_EQ(6, fwrite("hello\n", 1, 6, fp));
    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(0, st.st_size);
    }

    // Reaching buffer capacity triggers flush.
    EXPECT_EQ(10, fwrite("0123456789", 1, 10, fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(16, st.st_size);
    }

    // Remaining data stays buffered until fflush.
    EXPECT_EQ(3, fwrite("xyz", 1, 3, fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(16, st.st_size);
    }
    EXPECT_EQ(0, fflush(fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(19, st.st_size);
    }

    EXPECT_EQ(0, fclose(fp));
  }

  fp = fopen(fn, "r");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(0, setvbuf(fp, ubuf, _IOFBF, sizeof(ubuf)));
    char buf[32];
    EXPECT_EQ(19, fread(buf, 1, sizeof(buf), fp));
    EXPECT_EQ(0, memcmp(buf, "hello\n0123456789xyz", 19));
    EXPECT_EQ(0, fclose(fp));
  }

  EXPECT_EQ(0, remove(fn));
}

TEST(setvbuf_alloc_and_invalid) {
  const char fn[] = "tmp_setvbuf_alloc.txt";
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    // Invalid mode.
    errno = 0;
    EXPECT_TRUE(setvbuf(fp, NULL, 99, 16) != 0);
    EXPECT_EQ(EINVAL, errno);

    // User buffer with size 0.
    char ubuf[8];
    errno = 0;
    EXPECT_TRUE(setvbuf(fp, ubuf, _IOFBF, 0) != 0);
    EXPECT_EQ(EINVAL, errno);

    // NULL buffer with explicit size: library allocates buffer.
    EXPECT_EQ(0, setvbuf(fp, NULL, _IOFBF, 8));
    EXPECT_EQ(7, fwrite("1234567", 1, 7, fp));
    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(0, st.st_size);
    }
    EXPECT_EQ('8', fputc('8', fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(8, st.st_size);
    }

    // NULL buffer with size 0: defaults to BUFSIZ.
    EXPECT_EQ(0, setvbuf(fp, NULL, _IOLBF, 0));
    EXPECT_EQ(2, fwrite("ab", 1, 2, fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(8, st.st_size);
    }
    EXPECT_EQ('\n', fputc('\n', fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(11, st.st_size);
    }

    EXPECT_EQ(0, fclose(fp));
  }

  fp = fopen(fn, "r");
  if (EXPECT_NOT_NULL(fp)) {
    EXPECT_EQ(0, setvbuf(fp, NULL, _IOFBF, 8));
    char buf[16];
    EXPECT_EQ(11, fread(buf, 1, sizeof(buf), fp));
    EXPECT_EQ(0, memcmp(buf, "12345678ab\n", 11));
    EXPECT_EQ(0, fclose(fp));
  }

  EXPECT_EQ(0, remove(fn));
}

TEST(setbuf_test) {
  const char fn[] = "tmp_setbuf.txt";

  // setbuf(fp, NULL) -> unbuffered (_IONBF).
  FILE *fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    setbuf(fp, NULL);
    EXPECT_EQ(2, fwrite("hi", 1, 2, fp));
    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(2, st.st_size);
    }
    EXPECT_EQ(0, fclose(fp));
  }
  EXPECT_EQ(0, remove(fn));

  // setbuf(fp, buf) -> full buffered (_IOFBF) with BUFSIZ.
  char ubuf[BUFSIZ];
  fp = fopen(fn, "w");
  if (EXPECT_NOT_NULL(fp)) {
    setbuf(fp, ubuf);
    EXPECT_EQ(6, fwrite("line1\n", 1, 6, fp));
    struct stat st;
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(0, st.st_size);
    }
    EXPECT_EQ(0, fflush(fp));
    if (EXPECT_EQ(0, stat(fn, &st))) {
      EXPECT_EQ(6, st.st_size);
    }
    EXPECT_EQ(0, fclose(fp));
  }

  EXPECT_EQ(0, remove(fn));
}

XTEST_MAIN();
