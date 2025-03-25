#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stddef.h>
#include <stdio.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

// int readlinktest(int argc, char *argv[]) {
//   if (argc < 2) {
//     fprintf(stderr, "Usage: %s <pathname>\n", argv[0]);
//     exit(EXIT_FAILURE);
//   }

//   for (int i = 1; i < argc; ++i) {
//     const char *fn = argv[1];
//     char linkname[PATH_MAX];
//     // struct stat sb;
//     // if (lstat(fn, &sb) == -1) {
//     //     perror("lstat");
//     //     exit(EXIT_FAILURE);
//     // }
//     // char *linkname = malloc(sb.st_size + 1);
//     // if (linkname == NULL) {
//     //     fprintf(stderr, "insufficient memory\n");
//     //     exit(EXIT_FAILURE);
//     // }
//     // ssize_t r = readlink(fn, linkname, sizeof(linkname));
//     ssize_t r = readlinkat(AT_FDCWD, fn, linkname, sizeof(linkname));
//     if (r == -1) {
//       perror("readlink");
//       exit(EXIT_FAILURE);
//     }
//     // if (r > sb.st_size) {
//     //     fprintf(stderr, "symlink increased in size "
//     //                     "between lstat() and readlink()\n");
//     //     exit(EXIT_FAILURE);
//     // }
//     linkname[r] = '\0';
//     printf("%s -> %s\n", fn, linkname);
//   }
//   return EXIT_SUCCESS;
// }

// int realpathtest(int argc, char *argv[]) {
//   if (argc < 2) {
//     fprintf(stderr, "argc < 2\n");
//     return 1;
//   }

//   for (int i = 1; i < argc; ++i) {
//     char *p = realpath(argv[i], NULL);
//     printf("%s: %s\n", argv[i], p);
//     free(p);
//   }
//   return 0;
// }

// int stattest(int argc, char *argv[]) {
//   const char fn[] = "tmp_stat.txt";
//   FILE *fp = fopen(fn, "w");
//   if (fp == NULL) {
//     fprintf(stderr, "fopen failed\n");
//     return 1;
//   }

//   fprintf(fp, "Dummy\n");
//   fflush(fp);

//   // fp = fopen(fn, "r");
//   // if (fp == NULL) {
//   //   perror("fopen");
//   //   return 1;
//   // }

//   struct stat st;
//   struct stat *pst = &st;
//   memset(&st, 0xbb, sizeof(st));
//   // unsigned char buf[512];
//   // memset(buf, 0xbb, sizeof(buf));
//   // struct stat *pst = (struct stat*)buf;

//   int r;
//   // r = stat(fn, pst);
//   // r = fstat(fileno(fp), pst);
//   // r = fstatat(AT_FDCWD, fn, pst, 0);
//   r = lstat(fn, pst);
//   if (r != 0) {
//     perror("stat failed");
//     printf("result=%d\n", r);
//     return 1;
//   }

//   printf("r=%d, stat.mode: %x, isreg=%d, size=%llx\n", r, pst->st_mode, S_ISREG(pst->st_mode), pst->st_size);
//   for (size_t i = 0; i < sizeof(st); ++i) {
//   // for (size_t i = 0; i < sizeof(buf); ++i) {
//     printf("%02x ", ((unsigned char *)pst)[i]);
//     if (i % 16 == 15) printf("\n");
//   }
//   printf("\n");

//   printf("stat.size=%zu, &mode=%zu/%zu\n", sizeof(struct stat), offsetof(struct stat, st_mode), sizeof(((struct stat*)0)->st_mode));
//   return 0;
// }

// int waittest() {
//   // https://www.c-lang.net/wait/index.html
//   int         p_id;
//   int         status;
//   int         return_code = 0;

//   if ((p_id = fork()) == 0) {
//     /* 子プロセス */
//     printf("子プロセス開始\n");

//     sleep(10);

//     printf("子プロセス終了\n");
//   } else {
//     /* 親プロセス */
//     if (p_id != -1) {
//       /* 子プロセスの状態変化を待つ */
//       wait(&status);

//      /* 終了ステータスのチェック */
//       if (WIFEXITED(status)) {
//         printf("親プロセス : 子プロセスは終了ステータス%dで正常終了しました\n", WEXITSTATUS(status));
//       }
//       if (WIFSIGNALED(status)) {
//         printf("親プロセス : 子プロセスはシグナル番号%dで終了しました\n", WTERMSIG(status));
//       }

//       printf("親プロセス終了\n");
//     } else {
//       perror("親プロセス ");
//       return_code = 1;
//     }
//   }

//   return return_code;
// }

int chmodtest(int argc, char *argv[]) {
  if (argc < 3) {
    fprintf(stderr, "Usage: %s <pathname>\n", argv[0]);
    exit(EXIT_FAILURE);
  }

  int mode = strtol(argv[1], NULL, 8);
fprintf(stderr, "mode=%o\n", mode);
  for (int i = 2; i < argc; ++i) {
    const char *fn = argv[i];
fprintf(stderr, "  %d: %s\n", i, fn);
    // int r = chmod(fn, mode);
    // int r = fchmodat(-100, fn, mode, 0);
    int fd = open(fn, O_RDONLY);
    if (fd < 0) {
      perror("open");
      continue;
    }
    int r = fchmod(fd, mode);
    if (r < 0) {
      fprintf(stderr, "r=%d, errno=%d: ", r, errno);
      perror("chmod");
    }
    close(fd);
  }
  return EXIT_SUCCESS;
}

// int mkdirtest(int argc, char *argv[]) {
//   if (argc < 2) {
//     fprintf(stderr, "Usage: %s dir-name...\n", argv[0]);
//     exit(EXIT_FAILURE);
//   }

//   for (int i = 1; i < argc; ++i) {
//     const char *fn = argv[i];
//     int r = mkdir(fn, 0755);
//     if (r < 0) {
//       fprintf(stderr, "r=%d, errno=%d: ", r, errno);
//       perror("mkdir");
//     }
//   }
//   return EXIT_SUCCESS;
// }

// int unlinktest(int argc, char *argv[]) {
//   if (argc < 2) {
//     fprintf(stderr, "Usage: %s file-name...\n", argv[0]);
//     exit(EXIT_FAILURE);
//   }

//   for (int i = 1; i < argc; ++i) {
//     const char *fn = argv[i];
//     int r = unlink(fn);
//     if (r < 0) {
//       fprintf(stderr, "r=%d, errno=%d: ", r, errno);
//       perror("unlink");
//     }
//   }
//   return EXIT_SUCCESS;
// }

int main(int argc, char *argv[]) {
  // return readlinktest(argc, argv);
  // return realpathtest(argc, argv);
  // return stattest(argc, argv);
  // return waittest(argc, argv);
  return chmodtest(argc, argv);
  // return mkdirtest(argc, argv);
  // return unlinktest(argc, argv);
}
