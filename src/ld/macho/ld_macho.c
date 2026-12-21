#include "../config.h"

#if XCC_TARGET_PLATFORM == XCC_PLATFORM_APPLE
#include "../ld.h"

#include <assert.h>
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <unistd.h>

#include <mach-o/fixup-chains.h>
#include <mach-o/loader.h>
#include <mach-o/nlist.h>

#include "codesign.h"
#include "machoobj.h"
#include "table.h"
#include "util.h"

#define BASE_VMADDR  0x100000000ULL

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
  if (strncmp(sec->segname, SEG_TEXT, sizeof(sec->segname)) == 0) {
    if (strncmp(sec->sectname, SECT_TEXT, sizeof(sec->sectname)) == 0 ||
        (sec->flags & S_ATTR_PURE_INSTRUCTIONS) != 0)
      return OSEC_TEXT;
  }
assert(false);
  return OSEC_TEXT;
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

//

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

  OutSection osecs[OSEC_COUNT];

  // Segment layout info
  SegmentLayout text_layout;
  SegmentLayout linkedit_layout;
} LinkEditor;

void ld_init(LinkEditor *ld, int nfiles) {
  memset(ld, 0, sizeof(*ld));
  ld->files = calloc_or_die(sizeof(*ld->files) * nfiles);
  ld->nfiles = nfiles;
  ld->symbol_table = alloc_table();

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

static uint64_t ld_symbol_address(LinkEditor *ld, const Name *name) {
  MachoObj *obj = table_get(ld->symbol_table, name);
  if (obj == NULL)
    return (uint64_t)-1;
  struct nlist_64 *sym = table_get(obj->symbol_table, name);
  assert(sym != NULL);
  return macho_sym_address(obj, sym);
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

  // Treat remaining unresolved symbols as dynamic imports from libSystem.B.dylib.
  const Name *name;
  for (int it = 0; (it = table_iterate(unresolved, it, &name, NULL)) != -1; ) {
    ++error_count;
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
    }
  }
}

static bool ld_calc_address(LinkEditor *ld) {
  int n_text_sects = (ld->osecs[OSEC_TEXT].input_sections->len > 0);
  int n_data_const_sects = 0;
  int n_data_sects = 0;

  size_t cmds_size = calc_load_commands_size(n_text_sects, n_data_const_sects, n_data_sects);
  uint64_t header_end = sizeof(struct mach_header_64) + cmds_size;

  // __TEXT starts at fileoff = 0, vmaddr = BASE_VMADDR.
  // Reserve headroom after load commands so tools like `codesign` can append LC_CODE_SIGNATURE.
  ld->text_layout.vmaddr = BASE_VMADDR;
  ld->text_layout.fileoff = 0;
  uint64_t address = BASE_VMADDR + ALIGN(header_end + 128, 16);

  address = layout_out_section(&ld->osecs[OSEC_TEXT], address);
  ld->osecs[OSEC_TEXT].fileoff = ld->osecs[OSEC_TEXT].vmaddr - BASE_VMADDR;

  ld->text_layout.filesize = ALIGN(address - BASE_VMADDR, PAGE_SIZE_VAL);
  ld->text_layout.vmsize = ld->text_layout.filesize;

  uint64_t next_vmaddr = ld->text_layout.vmaddr + ld->text_layout.vmsize;
  uint64_t next_fileoff = ld->text_layout.fileoff + ld->text_layout.filesize;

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

static void ld_collect_section_data(LinkEditor *ld) {
  static const enum OutSecKind kDataKinds[] = {
    OSEC_TEXT,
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

static void build_chained_fixups(LinkEditor *ld, DataStorage *out) {
  data_init(out);

  // Reserve header space.
  struct dyld_chained_fixups_header hdr;
  memset(&hdr, 0, sizeof(hdr));
  data_append(out, &hdr, sizeof(hdr));
  data_align(out, 4);

  uint32_t starts_offset = out->len;
  uint32_t seg_count = 1;
  size_t image_hdr_size = ALIGN(sizeof(uint32_t) * (1 + seg_count), 8);
  unsigned char *img_hdr = calloc_or_die(image_hdr_size);
  memcpy(img_hdr, &seg_count, 4);
  data_append(out, img_hdr, image_hdr_size);

  uint32_t *seg_info_offsets = calloc_or_die(sizeof(uint32_t) * seg_count);

  // Patch seg_info_offset array.
  memcpy(out->buf + starts_offset + sizeof(uint32_t),
         seg_info_offsets, sizeof(uint32_t) * seg_count);

  // Build imports and symbol pool.
  data_align(out, 4);
  uint32_t imports_offset = out->len;

  DataStorage sym_pool;
  data_init(&sym_pool);
  data_push(&sym_pool, '\0');

  uint32_t symbols_offset = out->len;
  data_append(out, sym_pool.buf, sym_pool.len);
  data_align(out, 8);

  hdr.fixups_version = 0;
  hdr.starts_offset = starts_offset;
  hdr.imports_offset = imports_offset;
  hdr.symbols_offset = symbols_offset;
  hdr.imports_count = 0;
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

  int n_text_sects = (ld->osecs[OSEC_TEXT].size > 0);
  int n_data_const_sects = 0;
  int n_data_sects = 0;

  int seg_idx = 2;  // 0=__PAGEZERO, 1=__TEXT

  uint32_t ncmds = seg_idx + 1 + 5;  // +1 for __LINKEDIT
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
    OSEC_TEXT,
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
  if (unresolved.count > 0) {
    fprintf(stderr, "Unresolved: #%d\n", unresolved.count);
    const Name *name;
    for (int it = 0; (it = table_iterate(&unresolved, it, &name, NULL)) != -1;) {
      fprintf(stderr, "  %.*s\n", NAMES(name));
    }
    return 1;
  }

  ld_collect_sections(ld);

  if (!ld_calc_address(ld))
    return 1;
  ld_load_elf_objects(ld);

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
