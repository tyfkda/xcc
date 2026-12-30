#pragma once

#include <stdint.h>

// header of the LC_DYLD_CHAINED_FIXUPS payload
struct dyld_chained_fixups_header {
  uint32_t fixups_version;
  uint32_t starts_offset;
  uint32_t imports_offset;
  uint32_t symbols_offset;
  uint32_t imports_count;
  uint32_t imports_format;
  uint32_t symbols_format;
};

// This struct is embedded in dyld_chain_starts_in_image
// and passed down to the kernel for page-in linking
struct dyld_chained_starts_in_segment {
  uint32_t size;
  uint16_t page_size;
  uint16_t pointer_format;
  uint64_t segment_offset;
  uint32_t max_valid_pointer;
  uint16_t page_count;
  uint16_t page_start[1];
};

enum {
  DYLD_CHAINED_PTR_START_NONE   = 0xFFFF,
  DYLD_CHAINED_PTR_START_MULTI  = 0x8000,
  DYLD_CHAINED_PTR_START_LAST   = 0x8000,
};

// values for dyld_chained_starts_in_segment.pointer_format
enum {
  DYLD_CHAINED_PTR_64_OFFSET              =  6,
};

// values for dyld_chained_fixups_header.imports_format
enum {
  DYLD_CHAINED_IMPORT           = 1,
  DYLD_CHAINED_IMPORT_ADDEND    = 2,
  DYLD_CHAINED_IMPORT_ADDEND64  = 3,
};

// DYLD_CHAINED_IMPORT
struct dyld_chained_import {
#ifndef __NO_BITFIELD
  uint32_t lib_ordinal :  8,
           weak_import :  1,
           name_offset : 23;
#else
  uint32_t pack;
#endif
};
