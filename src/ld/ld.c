#include "../config.h"
#include "ld.h"

#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

#include "util.h"

#if XCC_TARGET_PLATFORM == XCC_PLATFORM_POSIX
static const char kDefaultEntryName[] = "_start";
#elif XCC_TARGET_PLATFORM == XCC_PLATFORM_APPLE
static const char kDefaultEntryName[] = "_main";
#endif

// search 'libXXX.a' from library paths.
static const char *search_library(Vector *lib_paths, const char *libname) {
  char libfn[128];  // TODO: Avoid overflow.
  snprintf(libfn, sizeof(libfn), "lib%s.a", libname);

  for (int i = 0; i < lib_paths->len; ++i) {
    const char *dir = lib_paths->data[i];
    const char *path = JOIN_PATHS(dir, libfn);
    if (is_file(path)) {
      return path;
    }
  }
  return NULL;
}

static void usage(FILE *fp) {
  fprintf(
      fp,
      "Usage: ld [options] file...\n"
      "Options:\n"
      "  -o <filename>       Set output filename (Default: a.out)\n"
      "  -l <name>           Add library\n"
      "  -L <path>           Add library path\n"
      "  -e <funcname>       Set entry function (Default: %s)\n",
      kDefaultEntryName
  );
}

static Vector *parse_options(int argc, char *argv[], Options *opts) {
  enum {
    OPT_HELP = 128,
    OPT_VERSION,
    OPT_OUTMAP,
  };

  static const struct option kOptions[] = {
    {"o", required_argument},  // Specify output filename
    {"e", required_argument},  // Entry name
    {"l", required_argument},  // Library
    {"L", required_argument},  // Add library path
    {"Map", required_argument, OPT_OUTMAP},  // Output map file
    {"-help", no_argument, OPT_HELP},
    {"v", no_argument, OPT_VERSION},
    {"-version", no_argument, OPT_VERSION},

    {NULL},
  };

  Vector *sources = new_vector();
  Vector *lib_paths = new_vector();
  int error_count = 0;
  for (;;) {
    int opt = optparse(argc, argv, kOptions);
    if (opt == -1) {
      if (optind >= argc)
        break;

      vec_push(sources, argv[optind++]);
      continue;
    }

    switch (opt) {
    default: assert(false); break;
    case OPT_HELP:
      usage(stdout);
      exit(0);
    case OPT_VERSION:
      show_version("ld", XCC_TARGET_ARCH);
      exit(0);
    case 'o':
      opts->ofn = optarg;
      break;
    case 'e':
      opts->entry = optarg;
      break;
    case 'l':
      {
        const char *path = search_library(lib_paths, optarg);
        if (path != NULL) {
          vec_push(sources, path);
        } else {
#if XCC_TARGET_PLATFORM != XCC_PLATFORM_APPLE
          fprintf(stderr, "%s: library not found\n", optarg);
          ++error_count;
#endif
        }
      }
      break;
    case 'L':
      vec_push(lib_paths, optarg);
      break;
    case OPT_OUTMAP:
      opts->outmapfn = optarg;
      break;
    case '?':
      fprintf(stderr, "Warning: unknown option: %s\n", argv[optind - 1]);
      break;
    }
  }
  if (error_count > 0)
    exit(1);

  return sources;
}

int main(int argc, char *argv[]) {
  Options opts = {
    .ofn = NULL,
    .entry = kDefaultEntryName,
    .outmapfn = NULL,
  };
  Vector *sources = parse_options(argc, argv, &opts);

  if (sources->len == 0)
    error("no input");

  if (opts.ofn == NULL)
    opts.ofn = "a.out";

#if XCC_TARGET_PLATFORM == XCC_PLATFORM_POSIX
  #define DO_LINK  do_link_elf
#elif XCC_TARGET_PLATFORM == XCC_PLATFORM_APPLE
  #define DO_LINK  do_link_macho
#else
  error("linking not supported on this platform");
#endif

  extern int DO_LINK(Vector *sources, const Options *opts);
  return DO_LINK(sources, &opts);
}
