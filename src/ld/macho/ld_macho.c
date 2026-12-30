#include "../config.h"

#if XCC_TARGET_PLATFORM == XCC_PLATFORM_APPLE
#include "../ld.h"

#include <assert.h>
#include <dlfcn.h>
#include <fcntl.h>
#include <inttypes.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <unistd.h>

#include <mach-o/fixup-chains.h>
#include <mach-o/loader.h>
#include <mach-o/nlist.h>
#include <mach-o/reloc.h>

#if XCC_TARGET_ARCH == XCC_ARCH_AARCH64
#include <mach-o/arm64/reloc.h>
#elif XCC_TARGET_ARCH == XCC_ARCH_X64
#include <mach-o/x86_64/reloc.h>
#else
#error "Unsupported architecture"
#endif

#include "codesign.h"
#include "machoobj.h"
#include "table.h"
#include "util.h"

#define BASE_VMADDR  0x100000000ULL

#if !defined(__NO_BITFIELD) || !defined(__XCC)
#define RELOC_SYMBOLNUM(rel)  ((rel)->r_symbolnum)
#define RELOC_LENGTH(rel)     ((rel)->r_length)
#define RELOC_EXTERN(rel)     ((rel)->r_extern)
#define RELOC_TYPE(rel)       ((rel)->r_type)
#define SET_DYLD_CHAINED_IMPORT(imp, ord, weak, off)  do { (imp)->lib_ordinal = (ord); (imp)->weak_import = (weak); (imp)->name_offset = (off);   } while (0)
#else
#define RELOC_SYMBOLNUM(rel)  ((rel)->r_pack & ((1U << 24) - 1U))
#define RELOC_LENGTH(rel)     (((rel)->r_pack >> 25) & 3U)
#define RELOC_EXTERN(rel)     (((rel)->r_pack >> 27) & 1U)
#define RELOC_TYPE(rel)       (((rel)->r_pack >> 28) & 0x0fU)
#define SET_DYLD_CHAINED_IMPORT(imp, ord, weak, off)  do { (imp)->pack = (((uint32_t)(ord) & 0xffU) | (((uint32_t)(weak) & 1U) << 8) | (((uint32_t)(off) & ((1U << 23) - 1U)) << 9));   } while (0)
#endif

static const char kDylinkerPath[] = "/usr/lib/dyld";
static const char kLibSystemPath[] = "/usr/lib/libSystem.B.dylib";

static inline bool sym_is_defined(const struct nlist_64 *sym) {
  return (sym->n_type & N_STAB) == 0 && (sym->n_type & N_TYPE) == N_SECT;
}

static inline bool sym_is_common(const struct nlist_64 *sym) {
  return (sym->n_type & N_STAB) == 0 && (sym->n_type & N_TYPE) == N_UNDF &&
         (sym->n_type & N_EXT) != 0 && sym->n_value != 0;
}

static inline bool sym_is_undef(const struct nlist_64 *sym) {
  return (sym->n_type & N_STAB) == 0 && (sym->n_type & N_TYPE) == N_UNDF &&
         (sym->n_type & N_EXT) != 0 && sym->n_value == 0;
}

static inline size_t calc_load_commands_size(int n_text_sects, int n_data_const_sects, int n_data_sects) {
  size_t size = 0;
  // __PAGEZERO
  size += sizeof(struct segment_command_64);
  // __TEXT
  size += sizeof(struct segment_command_64) + sizeof(struct section_64) * n_text_sects;
  // __DATA_CONST
  if (n_data_const_sects > 0)
    size += sizeof(struct segment_command_64) + sizeof(struct section_64) * n_data_const_sects;
  // __DATA
  if (n_data_sects > 0)
    size += sizeof(struct segment_command_64) + sizeof(struct section_64) * n_data_sects;
  // __LINKEDIT
  size += sizeof(struct segment_command_64);
  // LC_DYLD_CHAINED_FIXUPS
  size += sizeof(struct linkedit_data_command);
  // LC_LOAD_DYLINKER
  size += ALIGN(sizeof(struct dylinker_command) + sizeof(kDylinkerPath), 8);
  // LC_BUILD_VERSION
  size += sizeof(struct build_version_command);
  // LC_MAIN
  size += sizeof(struct entry_point_command);
  // LC_LOAD_DYLIB
  size += ALIGN(sizeof(struct dylib_command) + sizeof(kLibSystemPath), 8);
  return size;
}

//

enum OutSecKind {
  OSEC_TEXT,
  OSEC_STUBS,
  OSEC_CSTRING,
  OSEC_GOT,
  OSEC_CONST,
  OSEC_DATA,
  OSEC_MOD_INIT_FUNC,
  OSEC_BSS,
  OSEC_COUNT,
};

typedef struct {
  const char *segname;
  const char *sectname;
  uint32_t flags;
  uint32_t reserved2;
  uint64_t align;
  uint64_t vmaddr;
  uint64_t fileoff;
  uint64_t size;
  Vector *input_sections;  // <MachoSectionInfo*>
  DataStorage ds;
} OutSection;

static inline enum OutSecKind classify_section(const struct section_64 *sec) {
  uint32_t type = sec->flags & SECTION_TYPE;
  if (type == S_ZEROFILL)
    return OSEC_BSS;
  if (type == S_MOD_INIT_FUNC_POINTERS)
    return OSEC_MOD_INIT_FUNC;
  if (type == S_CSTRING_LITERALS || strncmp(sec->sectname, "__cstring", sizeof(sec->sectname)) == 0)
    return OSEC_CSTRING;
  if (strncmp(sec->segname, SEG_TEXT, sizeof(sec->segname)) == 0) {
    if (strncmp(sec->sectname, SECT_TEXT, sizeof(sec->sectname)) == 0 ||
        (sec->flags & S_ATTR_PURE_INSTRUCTIONS) != 0)
      return OSEC_TEXT;
    return OSEC_CSTRING;
  }
  if (strncmp(sec->sectname, "__const", sizeof(sec->sectname)) == 0)
    return OSEC_CONST;
  return OSEC_DATA;
}

static uint64_t layout_out_section(OutSection *os, uint64_t address) {
  if (os->input_sections->len == 0) {
    os->size = 0;
  } else {
    uint64_t start = address = ALIGN(address, os->align);
    for (int i = 0; i < os->input_sections->len; ++i) {
      MachoSectionInfo *secinfo = os->input_sections->data[i];
      uint64_t align = 1ULL << secinfo->sec->align;
      address = ALIGN(address, align);
      secinfo->address = address;
      address += secinfo->sec->size;
    }
    os->vmaddr = start;
    os->size = address - start;
  }
  return address;
}

typedef struct {
  const Name *name;
  uint32_t ordinal;  // Index in imports table (0-based)
  int32_t got_index;  // Index in __got (-1 if not allocated)
  int32_t stub_index;  // Index in __stubs (-1 if not allocated)
} ImportSym;

typedef struct {
  const Name *name;
  int32_t got_index;  // Index in __got for local/defined symbol accessed via GOT
} LocalGotSym;

typedef struct {
  uint64_t seg_offset;  // Offset within the owning segment (__DATA_CONST or __DATA)
  bool is_bind;
  uint32_t ordinal;  // For bind
  uint64_t target_vmaddr;  // For rebase
  int64_t addend;  // For bind
} FixupEntry;

//

typedef struct {
  const Name *name;
  const struct nlist_64 *sym;
  uint64_t address;
} CommonSym;

typedef struct {
  uint64_t vmaddr, fileoff, filesize, vmsize;
} SegmentLayout;

typedef struct {
  const char *filename;
  MachoObj *obj;
} File;

typedef struct {
  File *files;
  int nfiles;

  Table *symbol_table;  // <MachoObj*>
  Table *import_syms;  // <ImportSym*>
  Vector *import_list;  // <ImportSym*>
  Table *local_got_syms;  // <LocalGotSym*>
  Vector *local_got_list;  // <LocalGotSym*>
  Table *common_syms;  // <CommonSym*>
  Vector *common_list;  // <CommonSym*>

  OutSection osecs[OSEC_COUNT];

  // Segment layout info
  SegmentLayout text_layout;
  SegmentLayout data_const_layout;
  SegmentLayout data_layout;
  SegmentLayout linkedit_layout;
  bool has_data_const;
  bool has_data;
  int seg_idx_data_const;
  int seg_idx_data;
  int seg_count;

  uint32_t got_count;
  uint32_t stub_count;

  Vector *fixups_data_const;  // <FixupEntry*>
  Vector *fixups_data;  // <FixupEntry*>
} LinkEditor;

void ld_init(LinkEditor *ld, int nfiles) {
  memset(ld, 0, sizeof(*ld));
  ld->files = calloc_or_die(sizeof(*ld->files) * nfiles);
  ld->nfiles = nfiles;
  ld->symbol_table = alloc_table();
  ld->import_syms = alloc_table();
  ld->import_list = new_vector();
  ld->local_got_syms = alloc_table();
  ld->local_got_list = new_vector();
  ld->common_syms = alloc_table();
  ld->common_list = new_vector();
  ld->seg_idx_data_const = -1;
  ld->seg_idx_data = -1;
  ld->seg_count = 0;
  ld->fixups_data_const = new_vector();
  ld->fixups_data = new_vector();

  // Initialize output sections.
  static const struct {
    const char *segname;
    const char *sectname;
    uint32_t flags;
    uint32_t reserved2;
    uint64_t align;
  } kOutSectionTable[OSEC_COUNT] = {
    [OSEC_TEXT] = {
      SEG_TEXT, SECT_TEXT,
      S_ATTR_PURE_INSTRUCTIONS | S_ATTR_SOME_INSTRUCTIONS, 0, 4,
    },
    [OSEC_STUBS] = {
      SEG_TEXT, "__stubs",
      S_ATTR_PURE_INSTRUCTIONS | S_ATTR_SOME_INSTRUCTIONS | S_SYMBOL_STUBS, STUB_SIZE, 4,
    },
    [OSEC_CSTRING] = {
      SEG_TEXT, "__cstring", S_CSTRING_LITERALS, 0, 1,
    },
    [OSEC_GOT] = {
      "__DATA_CONST", "__got", S_NON_LAZY_SYMBOL_POINTERS, 0, 8,
    },
    [OSEC_CONST] = {
      "__DATA_CONST", "__const", S_REGULAR, 0, 8,
    },
    [OSEC_DATA] = {
      SEG_DATA, SECT_DATA, S_REGULAR, 0, 8,
    },
    [OSEC_MOD_INIT_FUNC] = {
      SEG_DATA, "__mod_init_func", S_MOD_INIT_FUNC_POINTERS, 0, 8,
    },
    [OSEC_BSS] = {
      SEG_DATA, SECT_BSS, S_ZEROFILL, 0, 8,
    },
  };

  for (int i = 0; i < OSEC_COUNT; ++i) {
    OutSection *os = &ld->osecs[i];
    os->segname = kOutSectionTable[i].segname;
    os->sectname = kOutSectionTable[i].sectname;
    os->flags = kOutSectionTable[i].flags;
    os->reserved2 = kOutSectionTable[i].reserved2;
    os->align = kOutSectionTable[i].align;
    os->input_sections = new_vector();
    data_init(&os->ds);
  }
}

void ld_load(LinkEditor *ld, int i, const char *filename) {
  char *ext = get_ext(filename);
  File *file = &ld->files[i];
  file->filename = filename;
  if (strcasecmp(ext, "o") == 0) {
    FILE *fp;
    if (!is_file(filename) || (fp = fopen(filename, "rb")) == NULL) {
      error("cannot open: %s\n", filename);
    } else {
      MachoObj *obj = read_macho(fp, filename);
      if (obj == NULL)
        exit(1);
      file->obj = obj;
    }
  } else {
    error("Unsupported file: %s", filename);
  }
}

static bool lookup_synthetic_symbol(const Name *name, uint64_t *out_addr) {
  static const char *const kSyntheticNames[] = {
    "___dso_handle",
    "__mh_execute_header",
  };
  for (size_t i = 0; i < ARRAY_SIZE(kSyntheticNames); ++i) {
    if (name->bytes == (int)strlen(kSyntheticNames[i]) &&
        memcmp(name->chars, kSyntheticNames[i], name->bytes) == 0) {
      *out_addr = BASE_VMADDR;
      return true;
    }
  }
  return false;
}

static uint64_t ld_symbol_address(LinkEditor *ld, const Name *name) {
  MachoObj *obj = table_get(ld->symbol_table, name);
  if (obj != NULL) {
    struct nlist_64 *sym = table_get(obj->symbol_table, name);
    assert(sym != NULL);
    if (sym_is_common(sym)) {
      CommonSym *cs = table_get(ld->common_syms, name);
      assert(cs != NULL);
      return cs->address;
    }
    return macho_sym_address(obj, sym);
  }
  uint64_t addr;
  if (lookup_synthetic_symbol(name, &addr))
    return addr;
  return (uint64_t)-1;
}

static ImportSym *get_or_add_import(LinkEditor *ld, const Name *name) {
  ImportSym *imp = table_get(ld->import_syms, name);
  if (imp == NULL) {
    imp = calloc_or_die(sizeof(*imp));
    imp->name = name;
    imp->ordinal = (uint32_t)ld->import_list->len;
    imp->got_index = -1;
    imp->stub_index = -1;
    table_put(ld->import_syms, name, imp);
    vec_push(ld->import_list, imp);
  }
  return imp;
}

static uint32_t ensure_import_got(LinkEditor *ld, ImportSym *imp) {
  if (imp->got_index < 0)
    imp->got_index = ld->got_count++;
  return imp->got_index;
}

static uint32_t ensure_import_stub(LinkEditor *ld, ImportSym *imp) {
  ensure_import_got(ld, imp);
  if (imp->stub_index < 0)
    imp->stub_index = ld->stub_count++;
  return imp->stub_index;
}

static uint32_t ensure_local_got(LinkEditor *ld, const Name *name) {
  LocalGotSym *lg = table_get(ld->local_got_syms, name);
  if (lg == NULL) {
    lg = calloc_or_die(sizeof(*lg));
    lg->name = name;
    lg->got_index = (int32_t)(ld->got_count++);
    table_put(ld->local_got_syms, name, lg);
    vec_push(ld->local_got_list, lg);
  }
  return lg->got_index;
}

static void add_fixup(LinkEditor *ld, uint64_t vmaddr, bool is_bind, uint32_t ordinal,
                      uint64_t target_vmaddr, int64_t addend) {
  FixupEntry *f = calloc_or_die(sizeof(*f));
  f->is_bind = is_bind;
  f->ordinal = ordinal;
  f->target_vmaddr = target_vmaddr;
  f->addend = addend;

  if (ld->has_data_const && vmaddr >= ld->data_const_layout.vmaddr &&
      vmaddr < ld->data_const_layout.vmaddr + ld->data_const_layout.vmsize) {
    f->seg_offset = vmaddr - ld->data_const_layout.vmaddr;
    vec_push(ld->fixups_data_const, f);
  } else if (ld->has_data && vmaddr >= ld->data_layout.vmaddr &&
             vmaddr < ld->data_layout.vmaddr + ld->data_layout.vmsize) {
    f->seg_offset = vmaddr - ld->data_layout.vmaddr;
    vec_push(ld->fixups_data, f);
  } else {
    error("Fixup address 0x%" PRIx64 " is not in __DATA_CONST or __DATA", vmaddr);
  }
}

static int ld_resolve_symbols(LinkEditor *ld, Table *unresolved) {
  int error_count = 0;

  for (int i = 0; i < ld->nfiles; ++i) {
    File *file = &ld->files[i];
    MachoObj *obj = file->obj;
    const Name *name;
    struct nlist_64 *sym;
    for (int it = 0; (it = table_iterate(obj->symbol_table, it, &name, (void**)&sym)) != -1; ) {
      if (sym_is_undef(sym)) {
        if (table_get(ld->symbol_table, name) == NULL)
          table_put(unresolved, name, (void*)name);
        continue;
      }

      MachoObj *prev = table_get(ld->symbol_table, name);
      if (prev != NULL) {
        struct nlist_64 *prev_sym = table_get(prev->symbol_table, name);

        if (sym_is_defined(sym)) {
          if (sym->n_desc & N_WEAK_DEF)
            continue;
          if (!sym_is_common(prev_sym) && !(prev_sym->n_desc & N_WEAK_DEF)) {
            fprintf(stderr, "Duplicate symbol: %.*s\n", NAMES(name));
            ++error_count;
            continue;
          }
        } else if (sym_is_common(sym)) {
          if (!sym_is_common(prev_sym) || sym->n_value <= prev_sym->n_value)
            continue;
        } else {
          continue;
        }
      }
      table_put(ld->symbol_table, name, obj);
      table_delete(unresolved, name);
    }
  }

  // Verify remaining unresolved symbols against libSystem.B.dylib.
  if (unresolved->count > 0) {
    void *libsystem = dlopen(kLibSystemPath, RTLD_LAZY | RTLD_LOCAL);
    if (libsystem == NULL) {
      fprintf(stderr, "Failed to open %s: %s\n", kLibSystemPath, dlerror());
      return ++error_count;
    }
    const Name *name;
    for (int it = 0; (it = table_iterate(unresolved, it, &name, NULL)) != -1; ) {
      uint64_t dummy;
      if (lookup_synthetic_symbol(name, &dummy))
        continue;
      bool found = false;
      if (name->bytes > 1 && name->chars[0] == '_') {
        assert(name->chars[name->bytes] == '\0');  // Assume all symbol names are nul-terminated.
        const char *cstr = name->chars + 1;
        found = dlsym(libsystem, cstr) != NULL;
      }
      if (found) {
        get_or_add_import(ld, name);
      } else {
        fprintf(stderr, "Undefined symbol: %.*s\n", NAMES(name));
        ++error_count;
      }
    }
    dlclose(libsystem);
  }

  // Collect final common symbols.
  {
    const Name *name;
    MachoObj *obj;
    for (int it = 0; (it = table_iterate(ld->symbol_table, it, &name, (void**)&obj)) != -1; ) {
      struct nlist_64 *sym = table_get(obj->symbol_table, name);
      if (sym != NULL && sym_is_common(sym)) {
        CommonSym *cs = calloc_or_die(sizeof(*cs));
        cs->name = name;
        cs->sym = sym;
        table_put(ld->common_syms, name, cs);
        vec_push(ld->common_list, cs);
        uint32_t align_pow = GET_COMM_ALIGN(sym->n_desc);
        uint64_t align = align_pow > 0 ? (1ULL << align_pow) : 8;
        if (align > ld->osecs[OSEC_BSS].align)
          ld->osecs[OSEC_BSS].align = align;
      }
    }
  }

  return error_count;
}

static void ld_collect_sections(LinkEditor *ld) {
  for (int i = 0; i < ld->nfiles; ++i) {
    File *file = &ld->files[i];
    MachoObj *obj = file->obj;
    for (uint32_t s = 0; s < obj->nsects; ++s) {
      MachoSectionInfo *secinfo = &obj->section_infos[s];
      if (secinfo->sec->size == 0)
        continue;
      enum OutSecKind kind = classify_section(secinfo->sec);
      vec_push(ld->osecs[kind].input_sections, secinfo);
      uint64_t align = 1ULL << secinfo->sec->align;
      if (align > ld->osecs[kind].align)
        ld->osecs[kind].align = align;

      // Scan relocations to allocate stub/GOT slots.
      for (uint32_t r = 0; r < secinfo->sec->nreloc; ++r) {
        const struct relocation_info *rel = &secinfo->relocs[r];
        if (!RELOC_EXTERN(rel))
          continue;
        uint32_t symnum = RELOC_SYMBOLNUM(rel);
        assert(symnum < obj->nsyms);
        const struct nlist_64 *sym = &obj->symtab[symnum];
        if ((sym->n_type & N_EXT) == 0)
          continue;
        const char *sname = &obj->strtab[sym->n_un.n_strx];
        const Name *name = alloc_name(sname, NULL, false);
        ImportSym *imp = table_get(ld->import_syms, name);

#if XCC_TARGET_ARCH == XCC_ARCH_AARCH64
        switch (RELOC_TYPE(rel)) {
        case ARM64_RELOC_BRANCH26:
          if (imp != NULL)
            ensure_import_stub(ld, imp);
          break;
        case ARM64_RELOC_GOT_LOAD_PAGE21:
        case ARM64_RELOC_GOT_LOAD_PAGEOFF12:
          if (imp != NULL)
            ensure_import_got(ld, imp);
          else
            ensure_local_got(ld, name);
          break;
        default:
          break;
        }
#elif XCC_TARGET_ARCH == XCC_ARCH_X64
        switch (RELOC_TYPE(rel)) {
        case X86_64_RELOC_BRANCH:
          if (imp != NULL)
            ensure_import_stub(ld, imp);
          break;
        case X86_64_RELOC_GOT_LOAD:
          if (imp != NULL)
            ensure_import_got(ld, imp);
          else
            ensure_local_got(ld, name);
          break;
        default:
          break;
        }
#endif
      }
    }
  }
}

static void generate_stubs_and_got(LinkEditor *ld) {
  // Initialize __got with zeroes and register fixups.
  if (ld->got_count > 0) {
    size_t got_bytes = (size_t)ld->got_count * sizeof(uint64_t);
    unsigned char *zeros = calloc_or_die(got_bytes);
    data_append(&ld->osecs[OSEC_GOT].ds, zeros, got_bytes);

    for (int i = 0; i < ld->import_list->len; ++i) {
      ImportSym *imp = ld->import_list->data[i];
      if (imp->got_index >= 0) {
        uint64_t got_addr = ld->osecs[OSEC_GOT].vmaddr + (uint64_t)imp->got_index * 8;
        add_fixup(ld, got_addr, true, imp->ordinal, 0, 0);
      }
    }
    for (int i = 0; i < ld->local_got_list->len; ++i) {
      LocalGotSym *lg = ld->local_got_list->data[i];
      uint64_t got_addr = ld->osecs[OSEC_GOT].vmaddr + (uint64_t)lg->got_index * 8;
      uint64_t target = ld_symbol_address(ld, lg->name);
      assert(target != (uint64_t)-1);
      add_fixup(ld, got_addr, false, 0, target, 0);
    }
  }

  // Generate __stubs.
  if (ld->stub_count > 0) {
    size_t stubs_bytes = (size_t)ld->stub_count * STUB_SIZE;
    unsigned char *buf = calloc_or_die(stubs_bytes);
    for (int i = 0; i < ld->import_list->len; ++i) {
      ImportSym *imp = ld->import_list->data[i];
      if (imp->stub_index < 0)
        continue;
      uint64_t stub_addr = ld->osecs[OSEC_STUBS].vmaddr + (uint64_t)imp->stub_index * STUB_SIZE;
      uint64_t got_addr = ld->osecs[OSEC_GOT].vmaddr + (uint64_t)imp->got_index * 8;
      unsigned char *p = buf + (size_t)imp->stub_index * STUB_SIZE;

#if XCC_TARGET_ARCH == XCC_ARCH_AARCH64
      int64_t page_diff = (int64_t)(got_addr >> 12) - (int64_t)(stub_addr >> 12);
      uint32_t adrp = 0x90000010U | (((uint32_t)page_diff & 0x03U) << 29) |
                      ((((uint32_t)page_diff >> 2) & 0x7ffffU) << 5);
      uint32_t ldr = 0xf9400210U | ((((uint32_t)got_addr & 0xfffU) >> 3) << 10);
      uint32_t br = 0xd61f0200U;
      memcpy(p + 0, &adrp, 4);
      memcpy(p + 4, &ldr, 4);
      memcpy(p + 8, &br, 4);
#elif XCC_TARGET_ARCH == XCC_ARCH_X64
      // jmpq *disp32(%rip)
      p[0] = 0xff;
      p[1] = 0x25;
      int32_t disp = (int32_t)((int64_t)got_addr - (int64_t)(stub_addr + 6));
      memcpy(p + 2, &disp, 4);
#endif
    }
    data_append(&ld->osecs[OSEC_STUBS].ds, buf, stubs_bytes);
  }
}

static bool ld_calc_address(LinkEditor *ld) {
  // Determine section counts and whether __DATA_CONST / __DATA exist.
  ld->osecs[OSEC_STUBS].size = (uint64_t)ld->stub_count * STUB_SIZE;
  ld->osecs[OSEC_GOT].size = (uint64_t)ld->got_count * sizeof(uint64_t);

  int n_text_sects = (ld->osecs[OSEC_TEXT].input_sections->len > 0) + (ld->stub_count > 0) +
                     (ld->osecs[OSEC_CSTRING].input_sections->len > 0);
  int n_data_const_sects = (ld->got_count > 0) + (ld->osecs[OSEC_CONST].input_sections->len > 0);
  int n_data_sects = (ld->osecs[OSEC_DATA].input_sections->len > 0) + (ld->osecs[OSEC_MOD_INIT_FUNC].input_sections->len > 0) + (ld->osecs[OSEC_BSS].input_sections->len > 0 || ld->common_list->len > 0);

  ld->has_data_const = n_data_const_sects > 0;
  ld->has_data = n_data_sects > 0;

  int seg_idx = 2;  // 0=__PAGEZERO, 1=__TEXT
  ld->seg_idx_data_const = n_data_const_sects > 0 ? seg_idx++ : -1;
  ld->seg_idx_data = n_data_sects > 0 ? seg_idx++ : -1;
  ld->seg_count = seg_idx + 1;  // +1 for __LINKEDIT

  size_t cmds_size = calc_load_commands_size(n_text_sects, n_data_const_sects, n_data_sects);
  uint64_t header_end = sizeof(struct mach_header_64) + cmds_size;

  // __TEXT starts at fileoff = 0, vmaddr = BASE_VMADDR.
  // Reserve headroom after load commands so tools like `codesign` can append LC_CODE_SIGNATURE.
  ld->text_layout.vmaddr = BASE_VMADDR;
  ld->text_layout.fileoff = 0;
  uint64_t address = BASE_VMADDR + ALIGN(header_end + 128, 16);

  address = layout_out_section(&ld->osecs[OSEC_TEXT], address);
  ld->osecs[OSEC_TEXT].fileoff = ld->osecs[OSEC_TEXT].vmaddr - BASE_VMADDR;

  if (ld->stub_count > 0) {
    address = ALIGN(address, ld->osecs[OSEC_STUBS].align);
    ld->osecs[OSEC_STUBS].vmaddr = address;
    ld->osecs[OSEC_STUBS].fileoff = address - BASE_VMADDR;
    address += ld->osecs[OSEC_STUBS].size;
  }

  address = layout_out_section(&ld->osecs[OSEC_CSTRING], address);
  ld->osecs[OSEC_CSTRING].fileoff = ld->osecs[OSEC_CSTRING].vmaddr - BASE_VMADDR;

  ld->text_layout.filesize = ALIGN(address - BASE_VMADDR, PAGE_SIZE_VAL);
  ld->text_layout.vmsize = ld->text_layout.filesize;

  uint64_t next_vmaddr = ld->text_layout.vmaddr + ld->text_layout.vmsize;
  uint64_t next_fileoff = ld->text_layout.fileoff + ld->text_layout.filesize;

  // __DATA_CONST
  if (ld->has_data_const) {
    ld->data_const_layout.vmaddr = next_vmaddr;
    ld->data_const_layout.fileoff = next_fileoff;
    uint64_t dc_cur = next_vmaddr;

    if (ld->got_count > 0) {
      dc_cur = ALIGN(dc_cur, 8);
      ld->osecs[OSEC_GOT].vmaddr = dc_cur;
      ld->osecs[OSEC_GOT].fileoff = next_fileoff + (dc_cur - next_vmaddr);
      dc_cur += ld->osecs[OSEC_GOT].size;
    }

    dc_cur = layout_out_section(&ld->osecs[OSEC_CONST], dc_cur);
    if (ld->osecs[OSEC_CONST].size > 0)
      ld->osecs[OSEC_CONST].fileoff = next_fileoff + (ld->osecs[OSEC_CONST].vmaddr - next_vmaddr);

    uint64_t dc_raw = dc_cur - next_vmaddr;
    ld->data_const_layout.filesize = ALIGN(dc_raw, PAGE_SIZE_VAL);
    ld->data_const_layout.vmsize = ld->data_const_layout.filesize;

    next_vmaddr += ld->data_const_layout.vmsize;
    next_fileoff += ld->data_const_layout.filesize;
  }

  // __DATA
  if (ld->has_data) {
    ld->data_layout.vmaddr = next_vmaddr;
    ld->data_layout.fileoff = next_fileoff;
    uint64_t d_cur = next_vmaddr;

    d_cur = layout_out_section(&ld->osecs[OSEC_DATA], d_cur);
    if (ld->osecs[OSEC_DATA].size > 0)
      ld->osecs[OSEC_DATA].fileoff = next_fileoff + (ld->osecs[OSEC_DATA].vmaddr - next_vmaddr);

    d_cur = layout_out_section(&ld->osecs[OSEC_MOD_INIT_FUNC], d_cur);
    if (ld->osecs[OSEC_MOD_INIT_FUNC].size > 0) {
      ld->osecs[OSEC_MOD_INIT_FUNC].fileoff =
          next_fileoff + (ld->osecs[OSEC_MOD_INIT_FUNC].vmaddr - next_vmaddr);
    }

    uint64_t init_end = d_cur;

    // __bss + common symbols (zerofill, no file space)
    if (ld->osecs[OSEC_BSS].input_sections->len > 0 || ld->common_list->len > 0) {
      d_cur = ALIGN(d_cur, ld->osecs[OSEC_BSS].align);
      uint64_t bss_start = d_cur;
      ld->osecs[OSEC_BSS].vmaddr = bss_start;
      ld->osecs[OSEC_BSS].fileoff = 0;

      for (int i = 0; i < ld->osecs[OSEC_BSS].input_sections->len; ++i) {
        MachoSectionInfo *secinfo = ld->osecs[OSEC_BSS].input_sections->data[i];
        uint64_t align = 1ULL << secinfo->sec->align;
        d_cur = ALIGN(d_cur, align);
        secinfo->address = d_cur;
        d_cur += secinfo->sec->size;
      }
      for (int i = 0; i < ld->common_list->len; ++i) {
        CommonSym *cs = ld->common_list->data[i];
        uint32_t align_pow = GET_COMM_ALIGN(cs->sym->n_desc);
        uint64_t align = align_pow > 0 ? (1ULL << align_pow) : 8;
        d_cur = ALIGN(d_cur, align);
        cs->address = d_cur;
        d_cur += cs->sym->n_value;
      }
      ld->osecs[OSEC_BSS].size = d_cur - bss_start;
    }

    uint64_t init_size = init_end - next_vmaddr;
    ld->data_layout.filesize = init_size > 0 ? ALIGN(init_size, PAGE_SIZE_VAL) : 0;
    ld->data_layout.vmsize = ALIGN(d_cur - next_vmaddr, PAGE_SIZE_VAL);

    next_vmaddr += ld->data_layout.vmsize;
    next_fileoff += ld->data_layout.filesize;
  }

  // __LINKEDIT
  ld->linkedit_layout.vmaddr = next_vmaddr;
  ld->linkedit_layout.fileoff = next_fileoff;

  return true;
}

static void ld_load_elf_objects(LinkEditor *ld) {
  for (int i = 0; i < ld->nfiles; ++i) {
    File *file = &ld->files[i];
    MachoObj *obj = file->obj;
    for (uint32_t j = 0; j < obj->nsects; ++j) {
      MachoSectionInfo *secinfo = &obj->section_infos[j];
      if (secinfo->sec->size == 0)
        continue;
      if ((secinfo->sec->flags & SECTION_TYPE) == S_ZEROFILL)
        continue;
      secinfo->content = read_or_die(obj->fp, NULL, obj->start_offset + secinfo->sec->offset, secinfo->sec->size,
                                     "read section content failed");
    }
  }
}

static uint64_t resolve_reloc_target(LinkEditor *ld, const MachoObj *obj,
                                     const struct relocation_info *rel,
                                     ImportSym **out_imp) {
  *out_imp = NULL;
  uint32_t symnum = RELOC_SYMBOLNUM(rel);
  if (!RELOC_EXTERN(rel)) {
    // Section-relative relocation (r_symbolnum is 1-based section index).
    assert(symnum >= 1 && symnum <= obj->nsects);
    return obj->section_infos[symnum - 1].address;
  }

  assert(symnum < obj->nsyms);
  const struct nlist_64 *sym = &obj->symtab[symnum];
  if ((sym->n_type & N_EXT) == 0) {
    return macho_sym_address(obj, sym);
  }

  const char *sname = &obj->strtab[sym->n_un.n_strx];
  const Name *name = alloc_name(sname, NULL, false);
  uint64_t addr = ld_symbol_address(ld, name);
  if (addr != (uint64_t)-1)
    return addr;

  ImportSym *imp = table_get(ld->import_syms, name);
  if (imp != NULL) {
    *out_imp = imp;
    return 0;
  }

  error("Unresolved symbol during relocation: %s", sname);
}

static int ld_resolve_relas(LinkEditor *ld) {
  int error_count = 0;
  for (int i = 0; i < ld->nfiles; ++i) {
    File *file = &ld->files[i];
    MachoObj *obj = file->obj;
    for (uint32_t s = 0; s < obj->nsects; ++s) {
      MachoSectionInfo *sec = &obj->section_infos[s];
      if (sec->sec->size == 0 || sec->content == NULL || sec->sec->nreloc == 0)
        continue;

      int64_t pending_addend = 0;
      for (uint32_t r = 0; r < sec->sec->nreloc; ++r) {
        const struct relocation_info *rel = &sec->relocs[r];

        uint32_t r_type = RELOC_TYPE(rel);
#if XCC_TARGET_ARCH == XCC_ARCH_AARCH64
        if (r_type == ARM64_RELOC_ADDEND) {
          // 24-bit signed addend stored in r_symbolnum.
          int32_t a = (int32_t)(RELOC_SYMBOLNUM(rel) & 0xffffffU);
          if (a & 0x800000)
            a |= (int32_t)0xff000000U;
          pending_addend = a;
          continue;
        }
        int64_t addend = pending_addend;
        pending_addend = 0;
#else
        UNUSED(pending_addend);
#endif

        uint64_t pc = sec->address + (uint32_t)rel->r_address;
        unsigned char *p = sec->content + (uint32_t)rel->r_address;

        ImportSym *imp;
        uint64_t target = resolve_reloc_target(ld, obj, rel, &imp);

#if XCC_TARGET_ARCH == XCC_ARCH_AARCH64
        switch (r_type) {
        case ARM64_RELOC_BRANCH26:
          {
            uint64_t dest = target;
            if (imp != NULL) {
              assert(imp->stub_index >= 0);
              dest = ld->osecs[OSEC_STUBS].vmaddr + (uint64_t)imp->stub_index * STUB_SIZE;
            }
            int64_t diff = (int64_t)(dest + (uint64_t)addend) - (int64_t)pc;
            uint32_t insn;
            memcpy(&insn, p, sizeof(insn));
            insn = (insn & 0xfc000000U) | (((uint32_t)(diff >> 2)) & 0x03ffffffU);
            memcpy(p, &insn, sizeof(insn));
          }
          break;

        case ARM64_RELOC_PAGE21:
          {
            uint64_t dest = target + (uint64_t)addend;
            int64_t page_diff = (int64_t)(dest >> 12) - (int64_t)(pc >> 12);
            uint32_t insn;
            memcpy(&insn, p, sizeof(insn));
            insn = (insn & ~0x60ffffe0U) | (((uint32_t)page_diff & 0x03U) << 29) |
                   ((((uint32_t)page_diff >> 2) & 0x7ffffU) << 5);
            memcpy(p, &insn, sizeof(insn));
          }
          break;

        case ARM64_RELOC_PAGEOFF12:
          {
            uint64_t dest = target + (uint64_t)addend;
            uint32_t insn;
            memcpy(&insn, p, sizeof(insn));
            uint32_t shift = 0;
            if ((insn & 0x3b000000U) == 0x39000000U) {
              // Unsigned offset load/store instruction.
              shift = (insn >> 30) & 3U;
              if (shift == 0 && (insn & 0x04800000U) == 0x04800000U)
                shift = 4;  // 128-bit SIMD/FP
            }
            uint32_t imm12 = (((uint32_t)dest & 0xfffU) >> shift) & 0xfffU;
            insn = (insn & ~(0xfffU << 10)) | (imm12 << 10);
            memcpy(p, &insn, sizeof(insn));
          }
          break;

        case ARM64_RELOC_GOT_LOAD_PAGE21:
        case ARM64_RELOC_GOT_LOAD_PAGEOFF12:
          {
            uint32_t got_idx;
            if (imp != NULL) {
              assert(imp->got_index >= 0);
              got_idx = (uint32_t)imp->got_index;
            } else {
              const struct nlist_64 *sym = &obj->symtab[RELOC_SYMBOLNUM(rel)];
              const Name *name = alloc_name(&obj->strtab[sym->n_un.n_strx], NULL, false);
              LocalGotSym *lg = table_get(ld->local_got_syms, name);
              assert(lg != NULL && lg->got_index >= 0);
              got_idx = (uint32_t)lg->got_index;
            }
            uint64_t got_addr = ld->osecs[OSEC_GOT].vmaddr + (uint64_t)got_idx * 8;
            uint32_t insn;
            memcpy(&insn, p, sizeof(insn));
            if (r_type == ARM64_RELOC_GOT_LOAD_PAGE21) {
              int64_t page_diff = (int64_t)(got_addr >> 12) - (int64_t)(pc >> 12);
              insn = (insn & ~0x60ffffe0U) | (((uint32_t)page_diff & 0x03U) << 29) |
                     ((((uint32_t)page_diff >> 2) & 0x7ffffU) << 5);
            } else {
              uint32_t imm12 = (((uint32_t)got_addr & 0xfffU) >> 3) & 0xfffU;
              insn = (insn & ~(0xfffU << 10)) | (imm12 << 10);
            }
            memcpy(p, &insn, sizeof(insn));
          }
          break;

        case ARM64_RELOC_UNSIGNED:
          if (RELOC_LENGTH(rel) == 3) {
            int64_t existing = 0;
            memcpy(&existing, p, 8);
            int64_t total_addend = existing + addend;
            if (imp != NULL) {
              add_fixup(ld, pc, true, imp->ordinal, 0, total_addend);
            } else {
              add_fixup(ld, pc, false, 0, target + (uint64_t)total_addend, 0);
            }
          } else {
            fprintf(stderr, "Unsupported ARM64_RELOC_UNSIGNED length: %u\n", RELOC_LENGTH(rel));
            ++error_count;
          }
          break;

        default:
          fprintf(stderr, "Unhandled arm64 relocation type: %u\n", r_type);
          ++error_count;
          break;
        }
#elif XCC_TARGET_ARCH == XCC_ARCH_X64
        switch (r_type) {
        case X86_64_RELOC_BRANCH:
          {
            uint64_t dest = target;
            if (imp != NULL) {
              assert(imp->stub_index >= 0);
              dest = ld->osecs[OSEC_STUBS].vmaddr + (uint64_t)imp->stub_index * STUB_SIZE;
            }
            int32_t existing = 0;
            memcpy(&existing, p, sizeof(existing));
            int32_t disp = (int32_t)((int64_t)dest + existing - (int64_t)(pc + sizeof(uint32_t)));
            memcpy(p, &disp, sizeof(disp));
          }
          break;

        case X86_64_RELOC_SIGNED:
          {
            int32_t existing = 0;
            memcpy(&existing, p, sizeof(existing));
            int32_t disp = (int32_t)((int64_t)target + existing - (int64_t)(pc + 4));
            memcpy(p, &disp, sizeof(disp));
          }
          break;

        case X86_64_RELOC_GOT_LOAD:
          {
            uint32_t got_idx;
            if (imp != NULL) {
              got_idx = (uint32_t)imp->got_index;
            } else {
              const struct nlist_64 *sym = &obj->symtab[RELOC_SYMBOLNUM(rel)];
              const Name *name = alloc_name(&obj->strtab[sym->n_un.n_strx], NULL, false);
              LocalGotSym *lg = table_get(ld->local_got_syms, name);
              assert(lg != NULL && lg->got_index >= 0);
              got_idx = (uint32_t)lg->got_index;
            }
            uint64_t got_addr = ld->osecs[OSEC_GOT].vmaddr + (uint64_t)got_idx * 8;
            int32_t disp = (int32_t)((int64_t)got_addr - (int64_t)(pc + 4));
            memcpy(p, &disp, sizeof(disp));
          }
          break;

        case X86_64_RELOC_UNSIGNED:
          if (RELOC_LENGTH(rel) == 3) {
            int64_t existing = 0;
            memcpy(&existing, p, sizeof(existing));
            if (imp != NULL)
              add_fixup(ld, pc, true, imp->ordinal, 0, existing);
            else
              add_fixup(ld, pc, false, 0, target + (uint64_t)existing, 0);
          } else {
            fprintf(stderr, "Unsupported X86_64_RELOC_UNSIGNED length: %u\n", RELOC_LENGTH(rel));
            ++error_count;
          }
          break;

        default:
          fprintf(stderr, "Unhandled x86_64 relocation type: %u\n", r_type);
          ++error_count;
          break;
        }
#endif
      }
    }
  }
  return error_count;
}

static void ld_collect_section_data(LinkEditor *ld) {
  static const enum OutSecKind kDataKinds[] = {
    OSEC_TEXT, OSEC_CSTRING, OSEC_CONST, OSEC_DATA, OSEC_MOD_INIT_FUNC,
  };
  for (size_t k = 0; k < ARRAY_SIZE(kDataKinds); ++k) {
    OutSection *os = &ld->osecs[kDataKinds[k]];
    for (int i = 0; i < os->input_sections->len; ++i) {
      MachoSectionInfo *secinfo = os->input_sections->data[i];
      uint64_t align = 1ULL << secinfo->sec->align;
      data_align(&os->ds, (int)align);
      assert(secinfo->content != NULL);
      data_append(&os->ds, secinfo->content, secinfo->sec->size);
    }
  }
}

static int compare_fixup(const void *a, const void *b) {
  const FixupEntry *fa = *(const FixupEntry *const *)a;
  const FixupEntry *fb = *(const FixupEntry *const *)b;
  if (fa->seg_offset != fb->seg_offset)
    return fa->seg_offset < fb->seg_offset ? -1 : 1;
  return 0;
}

static unsigned char *find_seg_ptr(LinkEditor *ld, bool is_data_const, uint64_t seg_offset) {
  static const enum OutSecKind kDcSecs[] = {OSEC_GOT, OSEC_CONST};
  static const enum OutSecKind kDSecs[] = {OSEC_DATA, OSEC_MOD_INIT_FUNC};
  uint64_t vmaddr = (is_data_const ? ld->data_const_layout.vmaddr : ld->data_layout.vmaddr) + seg_offset;
  const enum OutSecKind *secs = is_data_const ? kDcSecs : kDSecs;
  size_t count = 2;

  for (size_t i = 0; i < count; ++i) {
    OutSection *os = &ld->osecs[secs[i]];
    if (os->size > 0 && vmaddr >= os->vmaddr && vmaddr + 8 <= os->vmaddr + os->size)
      return os->ds.buf + (vmaddr - os->vmaddr);
  }
  error("Fixup offset 0x%" PRIx64 " does not map to any output section", seg_offset);
}

static void encode_segment_fixups(LinkEditor *ld, bool is_data_const, Vector *fixups,
                                  uint64_t seg_vmaddr, uint64_t seg_vmsize, DataStorage *out) {
  qsort(fixups->data, (size_t)fixups->len, sizeof(FixupEntry*), compare_fixup);

  uint16_t page_count = (uint16_t)(seg_vmsize / PAGE_SIZE_VAL);
  uint16_t *page_starts = malloc_or_die(sizeof(uint16_t) * page_count);
  for (uint16_t p = 0; p < page_count; ++p)
    page_starts[p] = DYLD_CHAINED_PTR_START_NONE;

  for (int i = 0; i < fixups->len; ++i) {
    FixupEntry *cur = fixups->data[i];
    uint16_t page = (uint16_t)(cur->seg_offset / PAGE_SIZE_VAL);
    uint16_t page_off = (uint16_t)(cur->seg_offset % PAGE_SIZE_VAL);
    if (page_starts[page] == DYLD_CHAINED_PTR_START_NONE)
      page_starts[page] = page_off;

    uint32_t next_stride = 0;
    if (i + 1 < fixups->len) {
      FixupEntry *nxt = fixups->data[i + 1];
      uint16_t nxt_page = (uint16_t)(nxt->seg_offset / PAGE_SIZE_VAL);
      if (nxt_page == page) {
        uint64_t diff = nxt->seg_offset - cur->seg_offset;
        assert(diff % 4 == 0 && (diff / 4) < (1ULL << 12));
        next_stride = (uint32_t)(diff / 4);
      }
    }

    uint64_t encoded = 0;
    if (cur->is_bind) {
      assert(cur->addend >= 0 && cur->addend <= 255);
      encoded = (1ULL << 63) |
                (((uint64_t)next_stride & 0xfffULL) << 51) |
                (((uint64_t)cur->addend & 0xffULL) << 24) |
                ((uint64_t)cur->ordinal & 0xffffffULL);
    } else {
      uint64_t runtime_offset = cur->target_vmaddr - BASE_VMADDR;
      encoded = (((uint64_t)next_stride & 0xfffULL) << 51) |
                (runtime_offset & 0xfffffffffULL);
    }

    unsigned char *slot = find_seg_ptr(ld, is_data_const, cur->seg_offset);
    memcpy(slot, &encoded, 8);
  }

  size_t struct_size = ALIGN(offsetof(struct dyld_chained_starts_in_segment, page_start) +
                             sizeof(uint16_t) * page_count, 4);
  unsigned char *buf = calloc_or_die(struct_size);
  struct dyld_chained_starts_in_segment hdr = {
    .size = (uint32_t)struct_size,
    .page_size = (uint16_t)PAGE_SIZE_VAL,
    .pointer_format = DYLD_CHAINED_PTR_64_OFFSET,
    .segment_offset = seg_vmaddr - BASE_VMADDR,
    .max_valid_pointer = 0,
    .page_count = page_count,
  };
  memcpy(buf, &hdr, offsetof(struct dyld_chained_starts_in_segment, page_start));
  memcpy(buf + offsetof(struct dyld_chained_starts_in_segment, page_start),
         page_starts, sizeof(uint16_t) * page_count);
  data_append(out, buf, struct_size);
}

static void build_chained_fixups(LinkEditor *ld, DataStorage *out) {
  data_init(out);

  // Reserve header space.
  struct dyld_chained_fixups_header hdr;
  memset(&hdr, 0, sizeof(hdr));
  data_append(out, &hdr, sizeof(hdr));
  data_align(out, 4);

  uint32_t starts_offset = out->len;
  uint32_t seg_count = ld->seg_count;
  size_t image_hdr_size = ALIGN(sizeof(uint32_t) * (1 + seg_count), 8);
  unsigned char *img_hdr = calloc_or_die(image_hdr_size);
  memcpy(img_hdr, &seg_count, 4);
  data_append(out, img_hdr, image_hdr_size);

  uint32_t *seg_info_offsets = calloc_or_die(sizeof(uint32_t) * seg_count);

  if (ld->seg_idx_data_const > 0 && ld->fixups_data_const->len > 0) {
    data_align(out, 4);
    seg_info_offsets[ld->seg_idx_data_const] = (uint32_t)(out->len - starts_offset);
    encode_segment_fixups(ld, true, ld->fixups_data_const,
                          ld->data_const_layout.vmaddr, ld->data_const_layout.vmsize, out);
  }
  if (ld->seg_idx_data > 0 && ld->fixups_data->len > 0) {
    data_align(out, 4);
    seg_info_offsets[ld->seg_idx_data] = (uint32_t)(out->len - starts_offset);
    encode_segment_fixups(ld, false, ld->fixups_data,
                          ld->data_layout.vmaddr, ld->data_layout.vmsize, out);
  }

  // Patch seg_info_offset array.
  memcpy(out->buf + starts_offset + sizeof(uint32_t),
         seg_info_offsets, sizeof(uint32_t) * seg_count);

  // Build imports and symbol pool.
  data_align(out, 4);
  uint32_t imports_offset = out->len;

  DataStorage sym_pool;
  data_init(&sym_pool);
  data_push(&sym_pool, '\0');

  for (int i = 0; i < ld->import_list->len; ++i) {
    ImportSym *imp = ld->import_list->data[i];
    uint32_t name_off = sym_pool.len;
    data_append(&sym_pool, imp->name->chars, imp->name->bytes);
    data_push(&sym_pool, '\0');

    struct dyld_chained_import entry;
    SET_DYLD_CHAINED_IMPORT(&entry, 1 /* /usr/lib/libSystem.B.dylib */, 0, name_off);
    data_append(out, &entry, sizeof(entry));
  }

  uint32_t symbols_offset = out->len;
  data_append(out, sym_pool.buf, sym_pool.len);
  data_align(out, 8);

  hdr.fixups_version = 0;
  hdr.starts_offset = starts_offset;
  hdr.imports_offset = imports_offset;
  hdr.symbols_offset = symbols_offset;
  hdr.imports_count = ld->import_list->len;
  hdr.imports_format = DYLD_CHAINED_IMPORT;
  hdr.symbols_format = 0;
  memcpy(out->buf, &hdr, sizeof(hdr));

  // Put final size info.
  ld->linkedit_layout.filesize = out->len;
  ld->linkedit_layout.vmsize = ALIGN(MAX(out->len, 1), PAGE_SIZE_VAL);
}

static bool out_macho_header(FILE *fp, uint32_t ncmds, uint32_t sizeofcmds) {
  struct mach_header_64 header = {
    .magic = MH_MAGIC_64,
    .cputype = CPU_TYPE,
    .cpusubtype = CPU_SUBTYPE,
    .filetype = MH_EXECUTE,
    .ncmds = ncmds,
    .sizeofcmds = sizeofcmds,
    .flags = MH_NOUNDEFS | MH_DYLDLINK | MH_TWOLEVEL | MH_PIE,
  };
  fwrite(&header, sizeof(header), 1, fp);
  return true;
}

static void write_section_header(FILE *fp, const OutSection *os) {
  struct section_64 sh;
  memset(&sh, 0, sizeof(sh));
  strncpy(sh.sectname, os->sectname, sizeof(sh.sectname));
  strncpy(sh.segname, os->segname, sizeof(sh.segname));
  sh.addr = os->vmaddr;
  sh.size = os->size;
  sh.offset = os->fileoff;
  sh.align = most_significant_bit(os->align);
  sh.flags = os->flags;
  sh.reserved2 = os->reserved2;
  fwrite(&sh, sizeof(sh), 1, fp);
}

static bool ld_output_exe(LinkEditor *ld, const char *ofn, uint64_t entry_address, const DataStorage *fixups_data) {
  FILE *fp;
  if (ofn == NULL) {
    fp = stdout;
  } else {
    // Remove existing file first to avoid stale kernel code-signature cache on macOS.
    unlink(ofn);

    const int mod = S_IRUSR | S_IWUSR | S_IXUSR | S_IRGRP | S_IXGRP | S_IROTH | S_IXOTH;  // 0755
    const int flag = O_WRONLY | O_CREAT | O_TRUNC;
    int fd = open(ofn, flag, mod);
    if (fd < 0) {
      perror("open failed");
      return false;
    }
    fp = fdopen(fd, "wb");
    if (fp == NULL) {
      close(fd);
      perror("fdopen failed");
      return false;
    }
  }

  int n_text_sects = (ld->osecs[OSEC_TEXT].size > 0) + (ld->stub_count > 0) +
                     (ld->osecs[OSEC_CSTRING].size > 0);
  int n_data_const_sects = (ld->got_count > 0) + (ld->osecs[OSEC_CONST].size > 0);
  int n_data_sects = (ld->osecs[OSEC_DATA].size > 0) + (ld->osecs[OSEC_MOD_INIT_FUNC].size > 0) + (ld->osecs[OSEC_BSS].size > 0);

  uint32_t ncmds = ld->seg_count + 5;
  uint32_t sizeofcmds = calc_load_commands_size(n_text_sects, n_data_const_sects, n_data_sects);
  out_macho_header(fp, ncmds, sizeofcmds);

  // 1. __PAGEZERO
  {
    struct segment_command_64 seg = {
      .cmd = LC_SEGMENT_64,
      .cmdsize = sizeof(seg),
      .segname = SEG_PAGEZERO,
      .vmaddr = 0,
      .vmsize = BASE_VMADDR,
      .fileoff = 0,
      .filesize = 0,
      .maxprot = VM_PROT_NONE,
      .initprot = VM_PROT_NONE,
      .nsects = 0,
      .flags = 0,
    };
    fwrite(&seg, sizeof(seg), 1, fp);
  }

  // 2. __TEXT
  {
    struct segment_command_64 seg = {
      .cmd = LC_SEGMENT_64,
      .cmdsize = (uint32_t)(sizeof(seg) + sizeof(struct section_64) * n_text_sects),
      .segname = SEG_TEXT,
      .vmaddr = ld->text_layout.vmaddr,
      .vmsize = ld->text_layout.vmsize,
      .fileoff = ld->text_layout.fileoff,
      .filesize = ld->text_layout.filesize,
      .maxprot = VM_PROT_READ | VM_PROT_EXECUTE,
      .initprot = VM_PROT_READ | VM_PROT_EXECUTE,
      .nsects = (uint32_t)n_text_sects,
      .flags = 0,
    };
    fwrite(&seg, sizeof(seg), 1, fp);
    if (ld->osecs[OSEC_TEXT].size > 0)
      write_section_header(fp, &ld->osecs[OSEC_TEXT]);
    if (ld->stub_count > 0)
      write_section_header(fp, &ld->osecs[OSEC_STUBS]);
    if (ld->osecs[OSEC_CSTRING].size > 0)
      write_section_header(fp, &ld->osecs[OSEC_CSTRING]);
  }

  // 3. __DATA_CONST
  if (n_data_const_sects > 0) {
    struct segment_command_64 seg = {
      .cmd = LC_SEGMENT_64,
      .cmdsize = (uint32_t)(sizeof(seg) + sizeof(struct section_64) * n_data_const_sects),
      .segname = "__DATA_CONST",
      .vmaddr = ld->data_const_layout.vmaddr,
      .vmsize = ld->data_const_layout.vmsize,
      .fileoff = ld->data_const_layout.fileoff,
      .filesize = ld->data_const_layout.filesize,
      .maxprot = VM_PROT_READ | VM_PROT_WRITE,
      .initprot = VM_PROT_READ | VM_PROT_WRITE,
      .nsects = (uint32_t)n_data_const_sects,
      .flags = SG_READ_ONLY,
    };
    fwrite(&seg, sizeof(seg), 1, fp);
    if (ld->got_count > 0)
      write_section_header(fp, &ld->osecs[OSEC_GOT]);
    if (ld->osecs[OSEC_CONST].size > 0)
      write_section_header(fp, &ld->osecs[OSEC_CONST]);
  }

  // 4. __DATA
  if (n_data_sects > 0) {
    struct segment_command_64 seg = {
      .cmd = LC_SEGMENT_64,
      .cmdsize = sizeof(seg) + sizeof(struct section_64) * n_data_sects,
      .segname = SEG_DATA,
      .vmaddr = ld->data_layout.vmaddr,
      .vmsize = ld->data_layout.vmsize,
      .fileoff = ld->data_layout.fileoff,
      .filesize = ld->data_layout.filesize,
      .maxprot = VM_PROT_READ | VM_PROT_WRITE,
      .initprot = VM_PROT_READ | VM_PROT_WRITE,
      .nsects = n_data_sects,
      .flags = 0,
    };
    fwrite(&seg, sizeof(seg), 1, fp);
    if (ld->osecs[OSEC_DATA].size > 0)
      write_section_header(fp, &ld->osecs[OSEC_DATA]);
    if (ld->osecs[OSEC_MOD_INIT_FUNC].size > 0)
      write_section_header(fp, &ld->osecs[OSEC_MOD_INIT_FUNC]);
    if (ld->osecs[OSEC_BSS].size > 0)
      write_section_header(fp, &ld->osecs[OSEC_BSS]);
  }

  // 5. __LINKEDIT
  {
    struct segment_command_64 seg = {
      .cmd = LC_SEGMENT_64,
      .cmdsize = sizeof(seg),
      .segname = SEG_LINKEDIT,
      .vmaddr = ld->linkedit_layout.vmaddr,
      .vmsize = ld->linkedit_layout.vmsize,
      .fileoff = ld->linkedit_layout.fileoff,
      .filesize = ld->linkedit_layout.filesize,
      .maxprot = VM_PROT_READ,
      .initprot = VM_PROT_READ,
      .nsects = 0,
      .flags = 0,
    };
    fwrite(&seg, sizeof(seg), 1, fp);
  }

  // LC_DYLD_CHAINED_FIXUPS
  {
    struct linkedit_data_command cmd = {
      .cmd = LC_DYLD_CHAINED_FIXUPS,
      .cmdsize = sizeof(cmd),
      .dataoff = ld->linkedit_layout.fileoff,
      .datasize = fixups_data->len,
    };
    fwrite(&cmd, sizeof(cmd), 1, fp);
  }

  // LC_LOAD_DYLINKER
  {
    uint32_t cmdsize = (uint32_t)ALIGN(sizeof(struct dylinker_command) + sizeof(kDylinkerPath), 8);
    unsigned char *buf = calloc_or_die(cmdsize);
    struct dylinker_command cmd = {
      .cmd = LC_LOAD_DYLINKER,
      .cmdsize = cmdsize,
      .name = { .offset = sizeof(struct dylinker_command) },
    };
    memcpy(buf, &cmd, sizeof(cmd));
    memcpy(buf + sizeof(cmd), kDylinkerPath, sizeof(kDylinkerPath));
    fwrite(buf, cmdsize, 1, fp);
  }

  // LC_BUILD_VERSION
  {
    struct build_version_command cmd = {
      .cmd = LC_BUILD_VERSION,
      .cmdsize = sizeof(cmd),
      .platform = PLATFORM_MACOS,
      .minos = 0x000e0000,  // 14.0.0
      .sdk = 0x000e0500,    // 14.5.0
      .ntools = 0,
    };
    fwrite(&cmd, sizeof(cmd), 1, fp);
  }

  // LC_MAIN
  {
    struct entry_point_command cmd = {
      .cmd = LC_MAIN,
      .cmdsize = sizeof(cmd),
      .entryoff = entry_address - BASE_VMADDR,
      .stacksize = 0,
    };
    fwrite(&cmd, sizeof(cmd), 1, fp);
  }

  // LC_LOAD_DYLIB (/usr/lib/libSystem.B.dylib)
  {
    uint32_t cmdsize = (uint32_t)ALIGN(sizeof(struct dylib_command) + sizeof(kLibSystemPath), 8);
    unsigned char *buf = calloc_or_die(cmdsize);
    struct dylib_command cmd = {
      .cmd = LC_LOAD_DYLIB,
      .cmdsize = cmdsize,
      .dylib = {
        .name = { .offset = sizeof(struct dylib_command) },
        .timestamp = 2,
        .current_version = 0x05470000,
        .compatibility_version = 0x00010000,
      },
    };
    memcpy(buf, &cmd, sizeof(cmd));
    memcpy(buf + sizeof(cmd), kLibSystemPath, sizeof(kLibSystemPath));
    fwrite(buf, cmdsize, 1, fp);
  }

  // Write section contents.
  static const enum OutSecKind kEmitOrder[] = {
    OSEC_TEXT, OSEC_STUBS, OSEC_CSTRING,
    OSEC_GOT, OSEC_CONST,
    OSEC_DATA, OSEC_MOD_INIT_FUNC,
  };
  for (size_t i = 0; i < ARRAY_SIZE(kEmitOrder); ++i) {
    const OutSection *os = &ld->osecs[kEmitOrder[i]];
    if (os->size == 0)
      continue;
    put_padding(fp, (long)os->fileoff);
    fwrite(os->ds.buf, os->ds.len, 1, fp);
  }

  // Write __LINKEDIT (chained fixups).
  if (fixups_data->len > 0) {
    put_padding(fp, ld->linkedit_layout.fileoff);
    fwrite(fixups_data->buf, fixups_data->len, 1, fp);
  }

  if (ofn != NULL)
    fclose(fp);

  return true;
}

int do_link_macho(Vector *sources, const Options *opts) {
  LinkEditor *ld = calloc_or_die(sizeof(*ld));
  ld_init(ld, sources->len);
  for (int i = 0; i < sources->len; ++i) {
    char *src = sources->data[i];
    ld_load(ld, i, src);
  }

  const Name *entry_name = alloc_name(opts->entry, NULL, false);
  Table unresolved;
  table_init(&unresolved);
  table_put(&unresolved, entry_name, (void*)entry_name);

  if (ld_resolve_symbols(ld, &unresolved) > 0)
    return 1;
  // if (unresolved.count > 0) {
  //   fprintf(stderr, "Unresolved: #%d\n", unresolved.count);
  //   const Name *name;
  //   for (int it = 0; (it = table_iterate(&unresolved, it, &name, NULL)) != -1;) {
  //     fprintf(stderr, "  %.*s\n", NAMES(name));
  //   }
  //   return 1;
  // }

  ld_collect_sections(ld);

  if (!ld_calc_address(ld))
    return 1;
  ld_load_elf_objects(ld);

  generate_stubs_and_got(ld);

  int error_count = ld_resolve_relas(ld);
  if (error_count > 0)
    return 1;

  ld_collect_section_data(ld);

  DataStorage fixups_data;
  build_chained_fixups(ld, &fixups_data);

  uint64_t entry_address = ld_symbol_address(ld, entry_name);
  if (!ld_output_exe(ld, opts->ofn, entry_address, &fixups_data))
    return 1;

  if (!adhoc_codesign(opts->ofn)) {
    fprintf(stderr, "Warning: codesign failed for %s\n", opts->ofn);
    return 1;
  }

  return 0;
}
#endif
