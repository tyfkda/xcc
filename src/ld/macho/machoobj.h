#pragma once

#include <stdio.h>  // FILE

#include <mach-o/loader.h>

struct nlist_64;
typedef struct Table Table;

typedef struct MachoSectionInfo {
  struct MachoObj *obj;
  struct section_64 *sec;

  uint64_t address;  // Assigned VM address
  unsigned char *content;
} MachoSectionInfo;

typedef struct MachoObj {
  FILE *fp;
  size_t start_offset;
  struct mach_header_64 header;
  Table *symbol_table;  // <nlist_64*>, global only

  MachoSectionInfo *section_infos;
  uint32_t nsects;
} MachoObj;

MachoObj *read_macho(FILE *fp, const char *fn);
uint64_t macho_sym_address(const MachoObj *obj, const struct nlist_64 *sym);
