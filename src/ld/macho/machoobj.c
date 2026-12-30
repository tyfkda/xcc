#include "../config.h"

#if XCC_TARGET_PLATFORM == XCC_PLATFORM_APPLE
#include "machoobj.h"

#include <string.h>

#include <mach-o/nlist.h>
#include <mach-o/reloc.h>

#include "table.h"
#include "util.h"

static void load_segments(MachoObj *obj, const struct segment_command_64 *seg, struct section_64 *sections, const char *fn) {
  if (obj->section_infos != NULL)
    error("Multiple LC_SEGMENT_64 commands not supported: %s", fn);

  MachoSectionInfo *section_infos = calloc_or_die(sizeof(MachoSectionInfo) * seg->nsects);
  for (uint32_t s = 0; s < seg->nsects; ++s) {
    struct section_64 *sec = &sections[s];
    MachoSectionInfo *secinfo = &section_infos[s];
    secinfo->obj = obj;
    secinfo->sec = sec;

    if (sec->nreloc > 0) {
      size_t rsize = sec->nreloc * sizeof(struct relocation_info);
      secinfo->relocs = read_or_die(obj->fp, NULL, obj->start_offset + sec->reloff, rsize,
                                    "read relocations failed");
    }
  }
  obj->section_infos = section_infos;
  obj->nsects = seg->nsects;
}

static void load_symtab(MachoObj *obj, const struct symtab_command *symtab_cmd, const char *fn) {
  FILE *fp = obj->fp;
  size_t start_offset = obj->start_offset;
  struct nlist_64 *syms = read_or_die(fp, NULL, start_offset + symtab_cmd->symoff,
                                      symtab_cmd->nsyms * sizeof(*syms), "read symtab failed");
  const char *strtab = NULL;
  if (symtab_cmd->strsize > 0) {
    strtab = read_or_die(fp, NULL, start_offset + symtab_cmd->stroff,
                          symtab_cmd->strsize, "read strtab failed");
  }

  for (uint32_t i = 0; i < symtab_cmd->nsyms; ++i) {
    struct nlist_64 *sym = &syms[i];
    if ((sym->n_type & N_STAB) != 0 || (sym->n_type & N_EXT) == 0)
      continue;
    uint32_t n_strx = sym->n_un.n_strx;
    if (n_strx >= symtab_cmd->strsize)
      error("Symbol name offset out of range in %s", fn);
    const char *sname = &strtab[n_strx];
    if (sname[0] == '\0')
      continue;
    const Name *name = alloc_name(sname, NULL, false);
    table_put(obj->symbol_table, name, sym);
  }
  obj->symtab = syms;
  obj->strtab = strtab;
  obj->nsyms = symtab_cmd->nsyms;
}

MachoObj *read_macho(FILE *fp, const char *fn) {
  long start_offset = ftell(fp);
  struct mach_header_64 hdr;
  if (fread(&hdr, sizeof(hdr), 1, fp) != 1 || hdr.magic != MH_MAGIC_64) {
    fprintf(stderr, "Not a 64-bit Mach-O file: %s\n", fn);
    return NULL;
  }
  if (hdr.filetype != MH_OBJECT) {
    fprintf(stderr, "Not a Mach-O object file: %s\n", fn);
    return NULL;
  }
  if (hdr.cputype != CPU_TYPE) {
    fprintf(stderr, "Unsupported CPU type in Mach-O file: %s\n", fn);
    return NULL;
  }

  MachoObj *obj = calloc_or_die(sizeof(*obj));
  obj->fp = fp;
  obj->start_offset = start_offset;
  obj->header = hdr;
  obj->symbol_table = alloc_table();

  unsigned char *cmdbuf = malloc_or_die(hdr.sizeofcmds);
  read_or_die(fp, cmdbuf, start_offset + sizeof(hdr), hdr.sizeofcmds, "read load commands failed");

  uint32_t offset = 0;
  const struct symtab_command *symtab_cmd = NULL;
  for (uint32_t i = 0; i < hdr.ncmds; ++i) {
    if (offset + sizeof(struct load_command) > hdr.sizeofcmds)
      error("Malformed load commands in %s", fn);

    const struct load_command *lc = (struct load_command*)(cmdbuf + offset);
    if (lc->cmdsize < sizeof(struct load_command) || offset + lc->cmdsize > hdr.sizeofcmds)
      error("Malformed load command size in %s", fn);

    switch (lc->cmd) {
    case LC_SEGMENT_64:
      {
        const struct segment_command_64 *seg = (struct segment_command_64*)(cmdbuf + offset);
        struct section_64 *sections = (struct section_64*)(cmdbuf + (offset + sizeof(*seg)));
        load_segments(obj, seg, sections, fn);
      }
      break;
    case LC_SYMTAB:
      {
        if (symtab_cmd != NULL)
          error("Multiple LC_SYMTAB commands not supported: %s", fn);
        symtab_cmd = (struct symtab_command*)(cmdbuf + offset);
      }
      break;
    default: break;
    }

    offset += lc->cmdsize;
  }

  if (symtab_cmd != NULL)
    load_symtab(obj, symtab_cmd, fn);

  return obj;
}

uint64_t macho_sym_address(const MachoObj *obj, const struct nlist_64 *sym) {
  if (sym->n_sect == NO_SECT || sym->n_sect > obj->nsects)
    return (uint64_t)-1;
  const MachoSectionInfo *secinfo = &obj->section_infos[sym->n_sect - 1];
  return secinfo->address + (sym->n_value - secinfo->sec->addr);
}
#endif
