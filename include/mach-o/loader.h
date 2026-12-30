#pragma once

#include <stdint.h>

#if __has_include(<mach/machine.h>)
#include <mach/machine.h>
#endif
#if __has_include(<mach/vm_prot.h>)
#include <mach/vm_prot.h>
#endif

struct mach_header_64 {
  uint32_t magic;
  int32_t cputype;
  int32_t cpusubtype;
  uint32_t filetype;
  uint32_t ncmds;
  uint32_t sizeofcmds;
  uint32_t flags;
  uint32_t reserved;
};

#define MH_MAGIC_64 0xfeedfacf

#define MH_OBJECT 0x1
#define MH_EXECUTE 0x2

/* Constants for the flags field of the mach_header */
#define MH_NOUNDEFS  0x1
#define MH_DYLDLINK  0x4
#define MH_TWOLEVEL  0x80
#define MH_SUBSECTIONS_VIA_SYMBOLS 0x2000
#define MH_PIE 0x200000

struct load_command {
  uint32_t cmd;
  uint32_t cmdsize;
};

#define LC_REQ_DYLD 0x80000000

#define LC_SYMTAB 0x2
#define LC_DYSYMTAB 0xb
#define LC_LOAD_DYLIB 0xc
#define LC_LOAD_DYLINKER 0xe
#define LC_SEGMENT_64 0x19
#define LC_MAIN (0x28|LC_REQ_DYLD)
#define LC_BUILD_VERSION 0x32
#define LC_DYLD_CHAINED_FIXUPS (0x34 | LC_REQ_DYLD) /* used with linkedit_data_command */

union lc_str {
  uint32_t offset;  /* offset to the string */
#ifndef __LP64__
  char     *ptr;    /* pointer to the string */
#endif
};

struct symtab_command {
  uint32_t cmd;
  uint32_t cmdsize;
  uint32_t symoff;
  uint32_t nsyms;
  uint32_t stroff;
  uint32_t strsize;
};

struct linkedit_data_command {
  uint32_t cmd;       /* LC_CODE_SIGNATURE, LC_SEGMENT_SPLIT_INFO,
                         LC_FUNCTION_STARTS, LC_DATA_IN_CODE,
                         LC_DYLIB_CODE_SIGN_DRS, LC_ATOM_INFO,
                         LC_LINKER_OPTIMIZATION_HINT,
                         LC_DYLD_EXPORTS_TRIE,
                         LC_FUNCTION_VARIANTS, LC_FUNCTION_VARIANT_FIXUPS,
                         LC_DYLD_CHAINED_FIXUPS, or LC_LAZY_LOAD_DYLIB_INFO */
  uint32_t cmdsize;   /* sizeof(struct linkedit_data_command) */
  uint32_t dataoff;   /* file offset of data in __LINKEDIT segment */
  uint32_t datasize;  /* file size of data in __LINKEDIT segment  */
};

struct dylinker_command {
  uint32_t cmd;       /* LC_ID_DYLINKER, LC_LOAD_DYLINKER or
                         LC_DYLD_ENVIRONMENT */
  uint32_t cmdsize;   /* includes pathname string */
  union lc_str name;  /* dynamic linker's path name */
};

struct entry_point_command {
  uint32_t cmd;        /* LC_MAIN only used in MH_EXECUTE filetypes */
  uint32_t cmdsize;    /* 24 */
  uint64_t entryoff;   /* file (__TEXT) offset of main() */
  uint64_t stacksize;  /* if not zero, initial stack size */
};

struct dylib {
  union lc_str name;               /* library's path name */
  uint32_t timestamp;              /* library's build time stamp */
  uint32_t current_version;        /* library's current version number */
  uint32_t compatibility_version;  /* library's compatibility vers number*/
};

struct dylib_command {
  uint32_t cmd;        /* LC_ID_DYLIB, LC_LOAD_{,WEAK_}DYLIB,
                          LC_REEXPORT_DYLIB */
  uint32_t cmdsize;    /* includes pathname string */
  struct dylib dylib;  /* the library identification */
};

struct dysymtab_command {
    uint32_t cmd;
    uint32_t cmdsize;
    uint32_t ilocalsym;
    uint32_t nlocalsym;
    uint32_t iextdefsym;
    uint32_t nextdefsym;
    uint32_t iundefsym;
    uint32_t nundefsym;
    uint32_t tocoff;
    uint32_t ntoc;
    uint32_t modtaboff;
    uint32_t nmodtab;
    uint32_t extrefsymoff;
    uint32_t nextrefsyms;
    uint32_t indirectsymoff;
    uint32_t nindirectsyms;
    uint32_t extreloff;
    uint32_t nextrel;
    uint32_t locreloff;
    uint32_t nlocrel;
};

struct segment_command_64 { /* for 64-bit architectures */
  uint32_t cmd;
  uint32_t cmdsize;
  char segname[16];
  uint64_t vmaddr;
  uint64_t vmsize;
  uint64_t fileoff;
  uint64_t filesize;
  int32_t maxprot;
  int32_t initprot;
  uint32_t nsects;
  uint32_t flags;
};

#define SG_READ_ONLY    0x10

struct build_version_command {
  uint32_t cmd;
  uint32_t cmdsize;
  uint32_t platform;
  uint32_t minos;
  uint32_t sdk;
  uint32_t ntools;
};

#define PLATFORM_MACOS 1

struct section_64 { /* for 64-bit architectures */
  char sectname[16];
  char segname[16];
  uint64_t addr;
  uint64_t size;
  uint32_t offset;
  uint32_t align;
  uint32_t reloff;
  uint32_t nreloc;
  uint32_t flags;
  uint32_t reserved1;
  uint32_t reserved2;
  uint32_t reserved3;
};

#define SECTION_TYPE         0x000000ff  /* 256 section types */
#define SECTION_ATTRIBUTES   0xffffff00  /*  24 section attributes */

#define S_REGULAR                   0x0
#define S_ZEROFILL                  0x1
#define S_CSTRING_LITERALS          0x2
#define S_NON_LAZY_SYMBOL_POINTERS  0x6
#define S_SYMBOL_STUBS              0x8
#define S_MOD_INIT_FUNC_POINTERS    0x9

#define S_ATTR_PURE_INSTRUCTIONS 0x80000000
#define S_ATTR_SOME_INSTRUCTIONS 0x00000400

#define SEG_PAGEZERO  "__PAGEZERO"
#define SEG_TEXT      "__TEXT"
#define SECT_TEXT     "__text"
#define SEG_DATA      "__DATA"
#define SECT_DATA     "__data"
#define SECT_BSS      "__bss"
#define SECT_COMMON   "__common"
#define SEG_LINKEDIT  "__LINKEDIT"
