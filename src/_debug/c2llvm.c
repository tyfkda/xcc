#include "../config.h"

#include <assert.h>
#include <ctype.h>
#include <inttypes.h>  // PRId64, PRIdPTR
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "cc_misc.h"
#include "codegen.h"
#include "emit_code.h"
#include "expr.h"
#include "fe_misc.h"
#include "initializer.h"
#include "ir.h"
#include "lexer.h"
#include "optimize.h"
#include "parser.h"
#include "regalloc.h"
#include "table.h"
#include "type.h"
#include "util.h"
#include "var.h"

#define _VRF_ALLOCATED     (1 << 30)

////////////////////////////////////////////////

extern void install_builtins(Vector *decls);

static char *kFxTypes[4] = {"i8", "i16", "i32", "i64"};

char *get_llvm_type(const Type *type) {
  switch (type->kind) {
  case TY_VOID:  return "void";
  case TY_PTR:   return "ptr";
  case TY_FIXNUM:
    {
      size_t size = type_size(type);
      return kFxTypes[most_significant_bit(size)];
    }
  case TY_FLONUM:
    return type_size(type) == 4 ? "float" : "double";
  case TY_STRUCT:
  case TY_ARRAY:
    return fmt("[%zu x i8]", type_size(type));
  default:  assert(false); break;
  }
}

static const char *get_llvm_struct_abi_type(const Type *type) {
  assert(type->kind == TY_STRUCT);
  size_t size = type_size(type);
  if (size == 0)
    return NULL;
  if (is_small_struct(type))
    return size <= 8 ? "i64" : "[2 x i64]";
#if STRUCT_ARG_AS_POINTER
  return "ptr";
#else
  return fmt("ptr byval([%zu x i8]) align %zu", size, align_size(type));
#endif
}

static bool has_sret(const Type *rettype) {
  return rettype->kind == TY_STRUCT && !is_small_struct(rettype) && type_size(rettype) > 0;
}

static const char *get_llvm_ret_type(const Type *rettype) {
  if (rettype->kind == TY_STRUCT) {
    size_t size = type_size(rettype);
    if (size == 0 || !is_small_struct(rettype))
      return "void";
    return size <= 8 ? "i64" : "[2 x i64]";
  }
  return get_llvm_type(rettype);
}

static const Type *cur_func_rettype;

char *get_llvm_type_from_vreg(const VReg *vreg) {
  if (vreg->flag & VRF_PTR)
    return "ptr";

  if (vreg->flag & VRF_FLONUM) {
    return vreg->vsize == VRegSize4 ? "float" : "double";
  } else {
    return kFxTypes[vreg->vsize];
  }
}

static void dump_vvreg(FILE *fp, VReg *vreg, RegAlloc *ra) {
  UNUSED(ra);

  if (!(vreg->flag & _VRF_ALLOCATED)) {
    fprintf(fp, "%%%d", vreg->phys + 1);  // Stored in phys.
    return;
  }

  // if (vreg->original == vreg) {
    fprintf(fp, "%%V%d", vreg->virt + 1);
  // } else {
  //   Vector *versions = ra->vreg_table[vreg->original->virt];
  //   int version;
  //   for (version = 0; version < versions->len; ++version) {
  //     if (versions->data[version] == vreg)
  //       break;
  //   }
  //   assert(version < versions->len);

  //   char buf[16], *p = buf + sizeof(buf);
  //   *(--p) = '\0';
  //   do {
  //     --version;
  //     *(--p) = 'a' + (version % 26);
  //     version /= 26;
  //   } while (version > 0);
  //   fprintf(fp, "v%d%s%s", vreg->original->virt, p, kSize[vreg->vsize]);
  // }
}

static void dump_vreg(FILE *fp, VReg *vreg, RegAlloc *ra) {
  assert(vreg != NULL);
  if (vreg->flag & VRF_CONST) {
#ifndef __NO_FLONUM
    if (vreg->flag & VRF_FLONUM) {
      fprintf(fp, "(%gf)", vreg->flonum.value);
      return;
    }
#endif
    fprintf(fp, "%" PRId64 "", vreg->fixnum);
  // } else if (vreg->phys >= 0) {
  //   assert(!(vreg->flag & VRF_SPILLED));
  //   char regtype = 'R';
  //   if (vreg->flag & VRF_FLONUM)
  //     regtype = 'F';
  //   fprintf(fp, "%c%d%s<v%d>", regtype, vreg->phys, kSize[vreg->vsize], vreg->virt);
  } else {
    dump_vvreg(fp, vreg, ra);
  }
}

// static void dump_vreg2(FILE *fp, VReg *vreg, RegAlloc *ra) {
//   if (vreg->flag & VRF_SPILLED) {
//     fprintf(fp, "spilled(v%d)", vreg->virt);
//   } else {
//     dump_vreg(fp, vreg, ra);
//   }
// }

static void dump_vregs(FILE *fp, const char *title, Vector *regs, bool newline) {
  fprintf(fp, "%s=[", title);
  for (int i = 0; i < regs->len; ++i) {
    VReg *vreg = regs->data[i];
    fprintf(fp, "%s%d", i == 0 ? "" : ",", vreg->virt);
  }
  if (newline)
    fprintf(fp, "]\n");
  else
    fprintf(fp, "]");
}

////////////////////////////////////////////////

static const char *escape_hex(int c) {
  char *s = malloc_or_die(5);
  // Escaping with hex-digits are not limited, so it may be broken if hex character followed.
  // Must use octal: octal is 3 digits.
  snprintf(s, 5, "\\%02x", c & 0xff);
  return s;
}

static const char *escape(int c) {
  switch (c) {
  case '\0': return "\\00";
  case '"': return "\\22";
  case '\\': return "\\5c";
  default:
    if (c < 0x20 || c >= 0x7f)
      return escape_hex(c);
    return NULL;
  }
}

static void escape_string_for_llvm(const char *str, size_t size, StringBuffer *sb) {
  const char *s, *p;
  const char *end = str + size;
  bool hex = false;
  for (s = p = str; p < end; ++p) {
    const char *e;
    if (hex && isxdigit(*p)) {
      e = escape_hex(*p);
    } else {
      e = escape(*p);
      if (e == NULL) {
        hex = false;
        continue;
      }
    }

    if (p > s)
      sb_append(sb, s, p);
    sb_append(sb, e, NULL);
    s = p + 1;
    hex = e[1] == 'x';
  }
  if (p > s) {
    assert(!hex);
    sb_append(sb, s, p);
  }
}

typedef struct {
  Vector *types;
  Vector *vals;
  size_t offset;
} EmitInitCtx;

static void emit_align(void *ud, int align) {
  EmitInitCtx *ctx = ud;
  if (align <= 1)
    return;
  size_t aligned = ALIGN(ctx->offset, (size_t)align);
  if (aligned > ctx->offset) {
    size_t pad = aligned - ctx->offset;
    vec_push(ctx->types, strdup(fmt("[%zu x i8]", pad)));
    vec_push(ctx->vals, "zeroinitializer");
    ctx->offset = aligned;
  }
}

static void emit_number(void *ud, const Type *type, Expr *var, int64_t offset) {
  EmitInitCtx *ctx = ud;
  const char *output;
  if (var == NULL) {
    if (type->kind == TY_PTR) {
      if (offset == 0)
        output = "null";
      else
        output = fmt("inttoptr (i64 %" PRId64 " to ptr)", offset);
    } else if (is_flonum(type)) {
      if (type_size(type) == 4) {
        union { uint32_t u; float f; } uf;
        uf.u = (uint32_t)offset;
        union { double d; uint64_t u; } ud2;
        ud2.d = (double)uf.f;
        output = fmt("0x%016" PRIx64, ud2.u);
      } else {
        output = fmt("0x%016" PRIx64, (uint64_t)offset);
      }
    } else {
      output = num(offset);
    }
  } else {
    const Name *name = var->var.name;
    Scope *scope;
    VarInfo *varinfo = scope_find(var->var.scope, name, &scope);
    assert(varinfo != NULL);
    if (!is_global_scope(scope) && varinfo->storage & VS_STATIC) {
      varinfo = varinfo->static_.svar;
      assert(varinfo != NULL);
      name = varinfo->ident->ident;
    }

    char *label = fmt_name(name);
    label = quote_label(label);
    if (offset == 0) {
      output = fmt("@%s", label);
    } else {
      output = fmt("getelementptr (i8, ptr @%s, i64 %" PRId64 ")", label, offset);
    }
  }

  vec_push(ctx->types, strdup(get_llvm_type(type)));
  vec_push(ctx->vals, strdup(output));
  ctx->offset += type_size(type);
}

static void emit_string(void *ud, Expr *str, size_t size) {
  EmitInitCtx *ctx = ud;
  assert(str->kind == EX_STR);
  size_t csize = type_size(str->type->pa.ptrof);
  size_t src_size = str->str.len * csize;
  if (src_size > size)
    src_size = size;

  StringBuffer sb;
  sb_init(&sb);
  sb_append(&sb, "\"", NULL);
  escape_string_for_llvm(str->str.buf, src_size /*- is_string*/, &sb);
  if (size > src_size) {
    static const char NULCHR[] = "\\00";
    for (size_t i = 0, n = size - src_size; i < n; ++i)
      sb_append(&sb, NULCHR, NULL);
  }
  sb_append(&sb, "\"", NULL);
  const char *escaped = sb_to_string(&sb);
  vec_push(ctx->types, strdup(fmt("[%zu x i8]", size)));
  vec_push(ctx->vals, strdup(fmt("c%s", escaped)));
  ctx->offset += size;
}

static void emit_varinfo(FILE *fp, const VarInfo *varinfo, const Initializer *init) {
  static const ConstructInitialValueVTable kVtable = {
    .emit_align = emit_align,
    .emit_number = emit_number,
    .emit_string = emit_string,
  };

  const Type *type = varinfo->type;
  size_t size = type_size(type);
  size_t align = align_size(type);
  const char *internal = "";
  if (varinfo->storage & VS_STATIC) {  // global
    internal = " internal";
  }
  const char *constant = "global";
  if (init != NULL && size > 0) {
    if (type->qualifier & TQ_CONST)
      constant = "constant";
  }

  const Name *name = varinfo->ident->ident;
  char *label = strdup(quote_label(fmt_name(name)));
  if (init != NULL && size > 0) {
    EmitInitCtx ctx = {
      .types = new_vector(),
      .vals = new_vector(),
      .offset = 0,
    };
    construct_initial_value(type, init, &kVtable, &ctx);
    if (ctx.offset < size) {
      size_t pad = size - ctx.offset;
      vec_push(ctx.types, strdup(fmt("[%zu x i8]", pad)));
      vec_push(ctx.vals, "zeroinitializer");
    }

    fprintf(fp, "@%s =%s %s ", label, internal, constant);
    if (ctx.types->len == 1) {
      fprintf(fp, "%s %s", (const char*)ctx.types->data[0], (const char*)ctx.vals->data[0]);
    } else {
      fprintf(fp, "<{ ");
      for (int i = 0; i < ctx.types->len; ++i) {
        if (i != 0)
          fprintf(fp, ", ");
        fprintf(fp, "%s", (const char*)ctx.types->data[i]);
      }
      fprintf(fp, " }> <{ ");
      for (int i = 0; i < ctx.types->len; ++i) {
        if (i != 0)
          fprintf(fp, ", ");
        fprintf(fp, "%s %s", (const char*)ctx.types->data[i], (const char*)ctx.vals->data[i]);
      }
      fprintf(fp, " }>");
    }
    if (align > 1)
      fprintf(fp, ", align %zu", align);
    fprintf(fp, "\n");
  } else {
    size = MAX(size, 1);
    fprintf(fp, "@%s =%s %s ", label, internal, constant);
    fprintf(fp, "[%zu x i8] zeroinitializer, align %zu\n", size, align);
  }
}

////////////////////////////////////////////////

static int tmpValNo;

static int load_value(FILE *fp, VReg *vreg, RegAlloc *ra) {
  if ((vreg->flag & (VRF_CONST | _VRF_ALLOCATED)) != _VRF_ALLOCATED)
    return -1;

  int valNo = ++tmpValNo;
  fprintf(fp, "\t%%%d = load %s, ptr ", valNo, get_llvm_type_from_vreg(vreg));
  dump_vreg(fp, vreg, ra);
  fprintf(fp, "\n");
  return valNo;
}

static void dump_value(FILE *fp, VReg *vreg, int valNo) {
  if (vreg->flag & VRF_CONST) {
#ifndef __NO_FLONUM
    if (vreg->flag & VRF_FLONUM) {
      union { double d; uint64_t u; } u;
      u.d = vreg->vsize == VRegSize4 ? (double)(float)vreg->flonum.value : vreg->flonum.value;
      fprintf(fp, "0x%016" PRIx64, u.u);
      return;
    }
#endif
    if (vreg->flag & VRF_PTR) {
      if (vreg->fixnum == 0)
        fprintf(fp, "null");
      else
        fprintf(fp, "inttoptr (i64 %" PRId64 " to ptr)", vreg->fixnum);
    } else {
      fprintf(fp, "%" PRId64, vreg->fixnum);
    }
  } else if (vreg->flag & _VRF_ALLOCATED) {
    fprintf(fp, "%%%d", valNo);
  } else {
    assert(vreg->phys > 0);
    fprintf(fp, "%%%d", vreg->phys);
  }
}

static int alloc_dst_val(VReg *dst) {
  int valNoDst = ++tmpValNo;
  if (!(dst->flag & _VRF_ALLOCATED)) {
    assert(dst->phys < 0);
    dst->phys = valNoDst;
  }
  return valNoDst;
}

static void store_dst(FILE *fp, VReg *dst, int valNoDst, RegAlloc *ra) {
  if (dst->flag & _VRF_ALLOCATED) {
    fprintf(fp, "\tstore %s %%%d, ptr ", get_llvm_type_from_vreg(dst), valNoDst);
    dump_vreg(fp, dst, ra);
    fprintf(fp, "\n");
  }
}

static void dir_bofs(FILE *fp, IR *ir, RegAlloc *ra) {
  VarInfo *varinfo = ir->bofs.frameinfo->varinfo;
  assert(varinfo != NULL);
  assert(is_local_storage(varinfo));

  VReg *dst = ir->dst;
  int valNoDst = alloc_dst_val(dst);

  VReg *vreg = varinfo->local.vreg;
  if (vreg == NULL) {
    fprintf(fp, "\t%%%d = getelementptr i8, ptr %%V%.*s", valNoDst, NAMES(varinfo->ident->ident));
  } else {
    fprintf(fp, "\t%%%d = getelementptr i8, ptr %%V%d", valNoDst, vreg->virt + 1);
  }
  if (ir->bofs.offset != 0) {
    fprintf(fp, ", i64 %" PRId64, ir->bofs.offset);
  }
  fprintf(fp, "\n");
  store_dst(fp, dst, valNoDst, ra);
}

static void dir_iofs(FILE *fp, IR *ir, RegAlloc *ra) {
  VReg *dst = ir->dst;
  int valNoDst = alloc_dst_val(dst);

  const Name *name = ir->iofs.label;
  char *label = quote_label(fmt_name(name));
  fprintf(fp, "\t%%%d = getelementptr i8, ptr @%s", valNoDst, label);
  if (ir->iofs.offset != 0) {
    fprintf(fp, ", i64 %" PRId64, ir->iofs.offset);
  }
  fprintf(fp, "\n");
  store_dst(fp, dst, valNoDst, ra);
}

static void dir_sofs(FILE *fp, IR *ir, RegAlloc *ra) {
  fprintf(fp, "\t");
  dump_vreg(fp, ir->dst, ra);
  fprintf(fp, " = %%sp %c %" PRId64 "\n", ir->opr1->fixnum >= 0 ? '+' : '-', ir->opr1->fixnum > 0 ? ir->opr1->fixnum : -ir->opr1->fixnum);
}

static void dir_load(FILE *fp, IR *ir, RegAlloc *ra) {
  int valNo = load_value(fp, ir->opr1, ra);
  int ptrValNo = -1;
  if (ir->load.offset != 0) {
    ptrValNo = ++tmpValNo;
    fprintf(fp, "\t%%%d = getelementptr i8, ptr ", ptrValNo);
    dump_value(fp, ir->opr1, valNo);
    fprintf(fp, ", i64 %" PRId64 "\n", ir->load.offset);
  }

  VReg *dst = ir->dst;
  int valNoDst = alloc_dst_val(dst);
  fprintf(fp, "\t%%%d = load %s, ptr ", valNoDst, get_llvm_type_from_vreg(ir->dst));
  if (ptrValNo >= 0)
    fprintf(fp, "%%%d", ptrValNo);
  else
    dump_value(fp, ir->opr1, valNo);
  fprintf(fp, "\n");
  store_dst(fp, dst, valNoDst, ra);
}

static void dir_store(FILE *fp, IR *ir, RegAlloc *ra) {
  int valNo1 = load_value(fp, ir->opr1, ra);
  int valNo2 = load_value(fp, ir->opr2, ra);
  int ptrValNo = -1;
  if (ir->store.offset != 0) {
    ptrValNo = ++tmpValNo;
    fprintf(fp, "\t%%%d = getelementptr i8, ptr ", ptrValNo);
    dump_value(fp, ir->opr2, valNo2);
    fprintf(fp, ", i64 %" PRId64 "\n", ir->store.offset);
  }

  fprintf(fp, "\tstore %s ", get_llvm_type_from_vreg(ir->opr1));
  dump_value(fp, ir->opr1, valNo1);
  fprintf(fp, ", ptr ");
  if (ptrValNo >= 0)
    fprintf(fp, "%%%d", ptrValNo);
  else
    dump_value(fp, ir->opr2, valNo2);
  fprintf(fp, "\n");
}

static void dir_unary(FILE *fp, IR *ir, RegAlloc *ra) {
  static const char *kOps[] = {
    [IR_NEG] = "sub", [IR_BITNOT] = "xor",
  };
  static const int kConsts[] = {
    [IR_NEG] = 0, [IR_BITNOT] = -1,
  };

  int valNo = load_value(fp, ir->opr1, ra);

  VReg *dst = ir->dst;
  int valNoDst = alloc_dst_val(dst);
  if (dst->flag & VRF_FLONUM) {
    assert(ir->kind == IR_NEG);
    fprintf(fp, "\t%%%d = fneg %s ", valNoDst, get_llvm_type_from_vreg(dst));
    dump_value(fp, ir->opr1, valNo);
    fprintf(fp, "\n");
  } else {
    fprintf(fp, "\t%%%d = %s %s %d, ", valNoDst, kOps[ir->kind], get_llvm_type_from_vreg(dst), kConsts[ir->kind]);
    dump_value(fp, ir->opr1, valNo);
    fprintf(fp, "\n");
  }
  store_dst(fp, dst, valNoDst, ra);
}

static void dir_bop(FILE *fp, IR *ir, RegAlloc *ra) {
  static const char *kSignedOps[] = {
    [IR_ADD] = "add", [IR_SUB] = "sub", [IR_MUL] = "mul", [IR_DIV] = "sdiv", [IR_MOD] = "srem",
    [IR_BITAND] = "and", [IR_BITOR] = "or", [IR_BITXOR] = "xor",
    [IR_LSHIFT] = "shl", [IR_RSHIFT] = "ashr",
  };
  static const char *kUnsignedOps[] = {
    [IR_ADD] = "add", [IR_SUB] = "sub", [IR_MUL] = "mul", [IR_DIV] = "udiv", [IR_MOD] = "urem",
    [IR_BITAND] = "and", [IR_BITOR] = "or", [IR_BITXOR] = "xor",
    [IR_LSHIFT] = "shl", [IR_RSHIFT] = "lshr",
  };
  static const char *kFloatOps[] = {
    [IR_ADD] = "fadd", [IR_SUB] = "fsub", [IR_MUL] = "fmul", [IR_DIV] = "fdiv",
  };

  int valNo1 = load_value(fp, ir->opr1, ra);
  int valNo2 = load_value(fp, ir->opr2, ra);

  VReg *dst = ir->dst;

  if ((ir->opr1->flag & VRF_PTR) && (ir->opr2->flag & VRF_PTR)) {
    const char *dst_ty = get_llvm_type_from_vreg(dst);
    int p1 = ++tmpValNo;
    fprintf(fp, "\t%%%d = ptrtoint ptr ", p1);
    dump_value(fp, ir->opr1, valNo1);
    fprintf(fp, " to %s\n", dst_ty);
    int p2 = ++tmpValNo;
    fprintf(fp, "\t%%%d = ptrtoint ptr ", p2);
    dump_value(fp, ir->opr2, valNo2);
    fprintf(fp, " to %s\n", dst_ty);
    int valNoDst = alloc_dst_val(dst);
    fprintf(fp, "\t%%%d = %s %s %%%d, %%%d\n", valNoDst, kSignedOps[ir->kind], dst_ty, p1, p2);
    store_dst(fp, dst, valNoDst, ra);
  } else if (ir->dst->flag & VRF_PTR) {
    assert(ir->opr1->flag & VRF_PTR);
    assert(!(ir->opr2->flag & VRF_PTR));
    int idxValNo = valNo2;
    bool negated = false;
    if (ir->kind == IR_SUB) {
      idxValNo = ++tmpValNo;
      fprintf(fp, "\t%%%d = sub %s 0, ", idxValNo, get_llvm_type_from_vreg(ir->opr2));
      dump_value(fp, ir->opr2, valNo2);
      fprintf(fp, "\n");
      negated = true;
    } else {
      assert(ir->kind == IR_ADD);
    }
    int valNoDst = alloc_dst_val(dst);
    fprintf(fp, "\t%%%d = getelementptr i8, ptr ", valNoDst);
    dump_value(fp, ir->opr1, valNo1);
    fprintf(fp, ", %s ", get_llvm_type_from_vreg(ir->opr2));
    if (negated)
      fprintf(fp, "%%%d", idxValNo);
    else
      dump_value(fp, ir->opr2, valNo2);
    fprintf(fp, "\n");
    store_dst(fp, dst, valNoDst, ra);
  } else if (dst->flag & VRF_FLONUM) {
    int valNoDst = alloc_dst_val(dst);
    fprintf(fp, "\t%%%d = %s %s ", valNoDst, kFloatOps[ir->kind], get_llvm_type_from_vreg(dst));
    dump_value(fp, ir->opr1, valNo1);
    fprintf(fp, ", ");
    dump_value(fp, ir->opr2, valNo2);
    fprintf(fp, "\n");
    store_dst(fp, dst, valNoDst, ra);
  } else {
    const char *op = (ir->opr1->flag & VRF_UNSIGNED) ? kUnsignedOps[ir->kind] : kSignedOps[ir->kind];
    int valNoDst = alloc_dst_val(dst);
    fprintf(fp, "\t%%%d = %s %s ", valNoDst, op, get_llvm_type_from_vreg(dst));
    dump_value(fp, ir->opr1, valNo1);
    fprintf(fp, ", ");
    dump_value(fp, ir->opr2, valNo2);
    fprintf(fp, "\n");
    store_dst(fp, dst, valNoDst, ra);
  }
}

static int emit_cmp(FILE *fp, enum ConditionKind cond, VReg *opr1, VReg *opr2, RegAlloc *ra) {
  static const char *kICondSigned[] = {NULL, NULL, "eq", "ne", "slt", "sle", "sge", "sgt"};
  static const char *kICondUnsigned[] = {NULL, NULL, "eq", "ne", "ult", "ule", "uge", "ugt"};
  static const char *kFCond[] = {NULL, NULL, "oeq", "une", "olt", "ole", "oge", "ogt"};

  int valNo1 = load_value(fp, opr1, ra);
  int valNo2 = load_value(fp, opr2, ra);
  int valNoTmp = ++tmpValNo;
  if (opr1->flag & VRF_FLONUM) {
    fprintf(fp, "\t%%%d = fcmp %s %s ", valNoTmp, kFCond[cond], get_llvm_type_from_vreg(opr1));
  } else {
    const char *cc = (opr1->flag & (VRF_UNSIGNED | VRF_PTR)) ? kICondUnsigned[cond] : kICondSigned[cond];
    fprintf(fp, "\t%%%d = icmp %s %s ", valNoTmp, cc, get_llvm_type_from_vreg(opr1));
  }
  dump_value(fp, opr1, valNo1);
  fprintf(fp, ", ");
  dump_value(fp, opr2, valNo2);
  fprintf(fp, "\n");
  return valNoTmp;
}

static void dir_cond(FILE *fp, IR *ir, RegAlloc *ra) {
  VReg *dst = ir->dst, *opr1 = ir->opr1, *opr2 = ir->opr2;

  assert(ir->cond.kind != COND_NONE);
  assert(ir->cond.kind != COND_ANY);
  int valNoTmp = emit_cmp(fp, ir->cond.kind, opr1, opr2, ra);

  int valNoDst = alloc_dst_val(dst);
  fprintf(fp, "\t%%%d = zext i1 %%%d to %s\n", valNoDst, valNoTmp, get_llvm_type_from_vreg(dst));
  store_dst(fp, dst, valNoDst, ra);
}

static void dir_cast(FILE *fp, IR *ir, RegAlloc *ra) {
  assert((ir->opr1->flag & VRF_CONST) == 0);
  const char *cast_opr;
  bool dst_flo = (ir->dst->flag & VRF_FLONUM) != 0;
  bool src_flo = (ir->opr1->flag & VRF_FLONUM) != 0;
  if (dst_flo && src_flo) {
    if (ir->dst->vsize > ir->opr1->vsize)
      cast_opr = "fpext";
    else if (ir->dst->vsize < ir->opr1->vsize)
      cast_opr = "fptrunc";
    else
      cast_opr = "bitcast";
  } else if (dst_flo && !src_flo) {
    cast_opr = (ir->opr1->flag & VRF_UNSIGNED) ? "uitofp" : "sitofp";
  } else if (!dst_flo && src_flo) {
    cast_opr = (ir->dst->flag & VRF_UNSIGNED) ? "fptoui" : "fptosi";
  } else {
    bool dst_ptr = (ir->dst->flag & VRF_PTR) != 0;
    bool src_ptr = (ir->opr1->flag & VRF_PTR) != 0;
    if (dst_ptr && !src_ptr) {
      cast_opr = "inttoptr";
    } else if (!dst_ptr && src_ptr) {
      cast_opr = "ptrtoint";
    } else if (dst_ptr && src_ptr) {
      cast_opr = "bitcast";
    } else if (ir->dst->vsize < ir->opr1->vsize) {
      cast_opr = "trunc";
    } else if (ir->dst->vsize > ir->opr1->vsize) {
      cast_opr = (ir->opr1->flag & VRF_UNSIGNED) ? "zext" : "sext";
    } else {
      cast_opr = "bitcast";
    }
  }

  int valNo = load_value(fp, ir->opr1, ra);
  VReg *dst = ir->dst;
  int valNoDst = alloc_dst_val(dst);
  fprintf(fp, "\t%%%d = %s %s ", valNoDst, cast_opr, get_llvm_type_from_vreg(ir->opr1));
  dump_value(fp, ir->opr1, valNo);
  fprintf(fp, " to %s\n", get_llvm_type_from_vreg(dst));
  store_dst(fp, dst, valNoDst, ra);
}

static void dir_mov(FILE *fp, IR *ir, RegAlloc *ra) {
  int valNo = load_value(fp, ir->opr1, ra);
  bool dst_ptr = (ir->dst->flag & VRF_PTR) != 0;
  bool src_ptr = (ir->opr1->flag & VRF_PTR) != 0;
  if (dst_ptr != src_ptr) {
    if (ir->opr1->flag & VRF_CONST) {
      fprintf(fp, "\tstore %s ", get_llvm_type_from_vreg(ir->dst));
      if (dst_ptr) {
        if (ir->opr1->fixnum == 0)
          fprintf(fp, "null");
        else
          fprintf(fp, "inttoptr (i64 %" PRId64 " to ptr)", ir->opr1->fixnum);
      } else {
        fprintf(fp, "%" PRId64, ir->opr1->fixnum);
      }
      fprintf(fp, ", ptr ");
      dump_vreg(fp, ir->dst, ra);
      fprintf(fp, "\n");
      return;
    }
    int convVal = ++tmpValNo;
    fprintf(fp, "\t%%%d = %s %s ", convVal, dst_ptr ? "inttoptr" : "ptrtoint",
            get_llvm_type_from_vreg(ir->opr1));
    dump_value(fp, ir->opr1, valNo);
    fprintf(fp, " to %s\n", get_llvm_type_from_vreg(ir->dst));
    fprintf(fp, "\tstore %s %%%d, ptr ", get_llvm_type_from_vreg(ir->dst), convVal);
    dump_vreg(fp, ir->dst, ra);
    fprintf(fp, "\n");
    return;
  }
  fprintf(fp, "\tstore %s ", get_llvm_type_from_vreg(ir->opr1));
  dump_value(fp, ir->opr1, valNo);
  fprintf(fp, ", ptr ");
  dump_vreg(fp, ir->dst, ra);
  fprintf(fp, "\n");
}

static void dir_result(FILE *fp, IR *ir, RegAlloc *ra) {
  if (ir->opr1 == NULL)  // No effect: suppress output.
    return;

  if (ir->dst == NULL && cur_func_rettype != NULL && cur_func_rettype->kind == TY_STRUCT) {
    if (has_sret(cur_func_rettype) || type_size(cur_func_rettype) == 0)
      return;  // Already copied into sret pointer (or empty struct).

    int valNo = load_value(fp, ir->opr1, ra);
    int offset = ir->result.index * 8;
    if (offset > 0) {
      int ptrVal = ++tmpValNo;
      fprintf(fp, "\t%%%d = getelementptr i8, ptr %%..retval, i64 %d\n", ptrVal, offset);
      fprintf(fp, "\tstore %s ", get_llvm_type_from_vreg(ir->opr1));
      dump_value(fp, ir->opr1, valNo);
      fprintf(fp, ", ptr %%%d\n", ptrVal);
    } else {
      fprintf(fp, "\tstore %s ", get_llvm_type_from_vreg(ir->opr1));
      dump_value(fp, ir->opr1, valNo);
      fprintf(fp, ", ptr %%..retval\n");
    }
    return;
  }

  int valNo = load_value(fp, ir->opr1, ra);

  if (ir->dst != NULL) {
    fprintf(fp, "\tstore %s ", get_llvm_type_from_vreg(ir->opr1));
    dump_value(fp, ir->opr1, valNo);
    fprintf(fp, ", ptr ");
    dump_vreg(fp, ir->dst, ra);
    fprintf(fp, "\n");
  } else {
    fprintf(fp, "\tstore %s ", get_llvm_type_from_vreg(ir->opr1));
    dump_value(fp, ir->opr1, valNo);
    fprintf(fp, ", ptr %%..retval\n");
  }
}

static void dir_jmp(FILE *fp, IR *ir, RegAlloc *ra) {
  UNUSED(ra);
  if (ir->jmp.cond == COND_NONE)
    return;
  assert(ir->jmp.cond == COND_ANY);
  fprintf(fp, "\tbr label %%%.*s\n", NAMES(ir->jmp.bb->label));
}

static void dir_tjmp(FILE *fp, IR *ir, RegAlloc *ra) {
  int valNo = load_value(fp, ir->opr1, ra);
  int valNoUnreachable = ++tmpValNo;

  const char *opr1_type = get_llvm_type_from_vreg(ir->opr1);
  fprintf(fp, "\tswitch %s ", opr1_type);
  dump_value(fp, ir->opr1, valNo);
  fprintf(fp, ", label %%.tjmp.%d [\n", valNoUnreachable);
  for (size_t i = 0, n = ir->tjmp.len; i < n; ++i) {
    BB *bb = ir->tjmp.bbs[i];
    fprintf(fp, "\t\t%s %zu,label %%%.*s\n", opr1_type, i, NAMES(bb->label));
  }
  fprintf(fp, "\t]\n");
  fprintf(fp, ".tjmp.%d:\tunreachable\n", valNoUnreachable);
}

static void dir_jmp_cond(FILE *fp, IR *ir, RegAlloc *ra, BB *nextbb) {
  assert(ir->jmp.cond != COND_ANY);
  int valNoCond = emit_cmp(fp, ir->jmp.cond, ir->opr1, ir->opr2, ra);
  fprintf(fp, "\tbr i1 %%%d, label %%%.*s, label %%%.*s\n", valNoCond, NAMES(ir->jmp.bb->label), NAMES(nextbb->label));
}

static void dir_pusharg(FILE *fp, IR *ir, RegAlloc *ra) {
  fprintf(fp, "\t; pusharg ");
  dump_vreg(fp, ir->opr1, ra);
  fprintf(fp, " (index=#%d)", ir->pusharg.index);
  fprintf(fp, "\n");
}

static bool used_va_start;
static bool used_va_end;
static bool used_va_copy;
static bool used_memcpy;

static void dir_call(FILE *fp, IR *ir, RegAlloc *ra) {
  int valNoFunc = -1;
  if (ir->call->label == NULL) {
    valNoFunc = load_value(fp, ir->opr1, ra);
  }

  VReg **args = ir->call->args;
  const Type **arg_types = ir->call->arg_types;
  int total = ir->call->total_arg_count;
  int *argValNos = total > 0 ? calloc_or_die(sizeof(int) * total) : NULL;
  const char **argAbiTypes = total > 0 ? calloc_or_die(sizeof(const char*) * total) : NULL;
  bool *argIsTempVal = total > 0 ? calloc_or_die(sizeof(bool) * total) : NULL;

  for (int i = 0; i < total; ++i) {
    VReg *arg = args[i];
    const Type *arg_type = arg_types != NULL ? arg_types[i] : NULL;
    int valNo = load_value(fp, arg, ra);

    if (arg_type != NULL && arg_type->kind == TY_STRUCT) {
      size_t size = type_size(arg_type);
      if (size == 0) {
        argAbiTypes[i] = NULL;
        continue;
      }
      const char *abi_ty = get_llvm_struct_abi_type(arg_type);
      argAbiTypes[i] = abi_ty;
      if (is_small_struct(arg_type)) {
        size_t buf_size = size <= 8 ? 8 : 16;
        int bufVal = ++tmpValNo;
        fprintf(fp, "\t%%%d = alloca [%zu x i8], align 8\n", bufVal, buf_size);
        fprintf(fp, "\tstore %s zeroinitializer, ptr %%%d\n", abi_ty, bufVal);
        used_memcpy = true;
        fprintf(fp, "\tcall void @llvm.memcpy.p0.p0.i64(ptr %%%d, ptr ", bufVal);
        dump_value(fp, arg, valNo);
        fprintf(fp, ", i64 %zu, i1 false)\n", size);
        int loadedVal = ++tmpValNo;
        fprintf(fp, "\t%%%d = load %s, ptr %%%d\n", loadedVal, abi_ty, bufVal);
        argValNos[i] = loadedVal;
        argIsTempVal[i] = true;
      } else {
#if STRUCT_ARG_AS_POINTER
        int bufVal = ++tmpValNo;
        fprintf(fp, "\t%%%d = alloca [%zu x i8], align %zu\n", bufVal, size, align_size(arg_type));
        used_memcpy = true;
        fprintf(fp, "\tcall void @llvm.memcpy.p0.p0.i64(ptr %%%d, ptr ", bufVal);
        dump_value(fp, arg, valNo);
        fprintf(fp, ", i64 %zu, i1 false)\n", size);
        argValNos[i] = bufVal;
        argIsTempVal[i] = true;
#else
        argValNos[i] = valNo;
#endif
      }
    } else {
      argAbiTypes[i] = get_llvm_type_from_vreg(arg);
      argValNos[i] = valNo;
    }
  }

  FrameInfo *sret_fi = ir->call->ret_struct_frameinfo;
  FrameInfo *small_ret_fi = ir->call->small_struct_result_frameinfo;
  const char *small_ret_ty = NULL;
  if (small_ret_fi != NULL)
    small_ret_ty = small_ret_fi->size <= 8 ? "i64" : "[2 x i64]";

  int valNoDst = -1;
  VReg *dst = ir->dst;
  if (sret_fi != NULL) {
    fprintf(fp, "\tcall void ");
  } else if (small_ret_fi != NULL) {
    valNoDst = ++tmpValNo;
    fprintf(fp, "\t%%%d = call %s ", valNoDst, small_ret_ty);
  } else if (dst != NULL) {
    valNoDst = alloc_dst_val(dst);
    fprintf(fp, "\t%%%d = call %s ", valNoDst, get_llvm_type_from_vreg(dst));
  } else {
    fprintf(fp, "\tcall void ");
  }
  if (ir->call->vaarg_start >= 0) {
    fprintf(fp, "(");
    int emitted = 0;
    if (sret_fi != NULL) {
      fprintf(fp, "ptr");
      ++emitted;
    }
    int n = ir->call->vaarg_start;
    for (int i = 0; i < n; ++i) {
      if (argAbiTypes[i] == NULL)
        continue;
      if (emitted++ != 0)
        fprintf(fp, ", ");
      fprintf(fp, "%s", argAbiTypes[i]);
    }
    fprintf(fp, "%s...) ", emitted > 0 ? ", " : "");
  }
  if (ir->call->label != NULL) {
    fprintf(fp, "@%.*s(", NAMES(ir->call->label));
  } else {
    dump_value(fp, ir->opr1, valNoFunc);
    fprintf(fp, "(");
  }

  int emitted = 0;
  if (sret_fi != NULL) {
    VarInfo *ret_vi = sret_fi->varinfo;
    assert(ret_vi != NULL);
    fprintf(fp, "ptr sret([%zu x i8]) align %zu %%V%.*s",
            sret_fi->size, align_size(ret_vi->type), NAMES(ret_vi->ident->ident));
    ++emitted;
  }
  for (int i = 0; i < total; ++i) {
    if (argAbiTypes[i] == NULL)
      continue;
    if (emitted++ != 0)
      fprintf(fp, ", ");
    fprintf(fp, "%s ", argAbiTypes[i]);
    if (argIsTempVal[i])
      fprintf(fp, "%%%d", argValNos[i]);
    else
      dump_value(fp, args[i], argValNos[i]);
  }
  fprintf(fp, ")\n");

  if (sret_fi != NULL) {
    if (dst != NULL) {
      VarInfo *ret_vi = sret_fi->varinfo;
      int ptrVal = alloc_dst_val(dst);
      fprintf(fp, "\t%%%d = getelementptr i8, ptr %%V%.*s\n", ptrVal, NAMES(ret_vi->ident->ident));
      store_dst(fp, dst, ptrVal, ra);
    }
  } else if (small_ret_fi != NULL) {
    VarInfo *ret_vi = small_ret_fi->varinfo;
    assert(ret_vi != NULL);
    fprintf(fp, "\tstore %s %%%d, ptr %%V%.*s\n", small_ret_ty, valNoDst, NAMES(ret_vi->ident->ident));
    if (dst != NULL) {
      int ptrVal = alloc_dst_val(dst);
      fprintf(fp, "\t%%%d = getelementptr i8, ptr %%V%.*s\n", ptrVal, NAMES(ret_vi->ident->ident));
      store_dst(fp, dst, ptrVal, ra);
    }
  } else if (dst != NULL) {
    store_dst(fp, dst, valNoDst, ra);
  }
}

static void dir_keep(FILE *fp, IR *ir, RegAlloc *ra) {
  UNUSED(ra);
  assert(ir->opr1 != NULL);
  fprintf(fp, "\t; keep ");
  dump_vreg(fp, ir->opr1, ra);
  if (ir->opr2 != NULL) {
    fprintf(fp, ", ");
    dump_vreg(fp, ir->opr2, ra);
  }
  fprintf(fp, "\n");
}

static void dir_subsp(FILE *fp, IR *ir, RegAlloc *ra) {
  int valNo = load_value(fp, ir->opr1, ra);
  VReg *dst = ir->dst;
  if (dst != NULL) {
    int valNoDst = alloc_dst_val(dst);
    fprintf(fp, "\t%%%d = alloca i8, %s ", valNoDst, get_llvm_type_from_vreg(ir->opr1));
    dump_value(fp, ir->opr1, valNo);
    fprintf(fp, ", align 16\n");
    store_dst(fp, dst, valNoDst, ra);
  }
}

static void dir_va_start(FILE *fp, IR *ir, RegAlloc *ra) {
  used_va_start = true;
  int valNo = load_value(fp, ir->opr1, ra);
  fprintf(fp, "\tcall void @llvm.va_start.p0(ptr ");
  dump_value(fp, ir->opr1, valNo);
  fprintf(fp, ")\n");
}

static void dir_va_end(FILE *fp, IR *ir, RegAlloc *ra) {
  used_va_end = true;
  int valNo = load_value(fp, ir->opr1, ra);
  fprintf(fp, "\tcall void @llvm.va_end.p0(ptr ");
  dump_value(fp, ir->opr1, valNo);
  fprintf(fp, ")\n");
}

static void dir_va_copy(FILE *fp, IR *ir, RegAlloc *ra) {
  used_va_copy = true;
  int valNo1 = load_value(fp, ir->opr1, ra);
  int valNo2 = load_value(fp, ir->opr2, ra);
  fprintf(fp, "\tcall void @llvm.va_copy.p0(ptr ");
  dump_value(fp, ir->opr1, valNo1);
  fprintf(fp, ", ptr ");
  dump_value(fp, ir->opr2, valNo2);
  fprintf(fp, ")\n");
}

static void dir_va_arg(FILE *fp, IR *ir, RegAlloc *ra) {
  int valNo = load_value(fp, ir->opr1, ra);
  VReg *dst = ir->dst;
  int valNoDst = alloc_dst_val(dst);
  fprintf(fp, "\t%%%d = va_arg ptr ", valNoDst);
  dump_value(fp, ir->opr1, valNo);
  fprintf(fp, ", %s\n", get_llvm_type_from_vreg(dst));
  store_dst(fp, dst, valNoDst, ra);
}

#define dir_load_s   dir_load
#define dir_store_s   dir_store
#define dir_add   dir_bop
#define dir_sub   dir_bop
#define dir_mul   dir_bop
#define dir_div   dir_bop
#define dir_mod   dir_bop
#define dir_bitand   dir_bop
#define dir_bitor   dir_bop
#define dir_bitxor   dir_bop
#define dir_lshift   dir_bop
#define dir_rshift   dir_bop
#define dir_neg   dir_unary
#define dir_bitnot   dir_unary

static void (*kIrTable[])(FILE *fp, IR *ir, RegAlloc *ra) = {
  [IR_BOFS] = dir_bofs, [IR_IOFS] = dir_iofs, [IR_SOFS] = dir_sofs,
  [IR_LOAD] = dir_load, [IR_LOAD_S] = dir_load_s, [IR_STORE] = dir_store, [IR_STORE_S] = dir_store_s,

  [IR_ADD] = dir_add, [IR_SUB] = dir_sub, [IR_MUL] = dir_mul, [IR_DIV] = dir_div,
  [IR_MOD] = dir_mod, [IR_BITAND] = dir_bitand, [IR_BITOR] = dir_bitor,
  [IR_BITXOR] = dir_bitxor, [IR_LSHIFT] = dir_lshift, [IR_RSHIFT] = dir_rshift,
  [IR_COND] = dir_cond,

  [IR_NEG] = dir_neg, [IR_BITNOT] = dir_bitnot, [IR_CAST] = dir_cast,
  [IR_MOV] = dir_mov, [IR_RESULT] = dir_result,

  [IR_JMP] = dir_jmp, [IR_TJMP] = dir_tjmp,
  [IR_PUSHARG] = dir_pusharg, [IR_CALL] = dir_call,
  [IR_SUBSP] = dir_subsp, [IR_KEEP] = dir_keep,
  [IR_VA_START] = dir_va_start, [IR_VA_END] = dir_va_end,
  [IR_VA_COPY] = dir_va_copy, [IR_VA_ARG] = dir_va_arg,
};

static void dump_func_param(FILE *fp, const Type *functype, bool is_def) {
  int emitted = 0;
  const Type *rettype = functype->func.ret;
  if (has_sret(rettype)) {
    fprintf(fp, "ptr sret([%zu x i8]) align %zu", type_size(rettype), align_size(rettype));
    if (is_def)
      fprintf(fp, " %%.param..._RETBUFPTR");
    ++emitted;
  }
  if (functype->func.param_vars != NULL) {
    for (int i = 0; i < functype->func.param_vars->len; ++i) {
      VarInfo *varinfo = functype->func.param_vars->data[i];
      const Type *type = varinfo->type;
      const char *ty_str;
      if (type->kind == TY_STRUCT) {
        ty_str = get_llvm_struct_abi_type(type);
        if (ty_str == NULL)
          continue;
      } else if (varinfo->local.vreg != NULL) {
        ty_str = get_llvm_type_from_vreg(varinfo->local.vreg);
      } else {
        ty_str = get_llvm_type(type);
      }
      if (emitted++ != 0)
        fprintf(fp, ", ");
      if (is_def)
        fprintf(fp, "%s %%.param.%.*s", ty_str, NAMES(varinfo->ident->ident));
      else
        fprintf(fp, "%s", ty_str);
    }
  } else if (functype->func.params != NULL) {
    for (int i = 0; i < functype->func.params->len; ++i) {
      const Type *type = functype->func.params->data[i];
      const char *ty_str;
      if (type->kind == TY_STRUCT) {
        ty_str = get_llvm_struct_abi_type(type);
        if (ty_str == NULL)
          continue;
      } else {
        ty_str = get_llvm_type(type);
      }
      if (emitted++ != 0)
        fprintf(fp, ", ");
      fprintf(fp, "%s", ty_str);
    }
  }

  if (functype->func.vaargs)
    fprintf(fp, "%s...", emitted > 0 ? ", " : "");
}

static void dump_func_ir(FILE *fp, Function *func) {
  FuncBackend *fnbe = func->extra;

  bool emit = fnbe != NULL;    // Code emission is not omitted.
  VarInfo *funcvi = scope_find(global_scope, func->ident->ident, NULL);
  assert(funcvi != NULL);
  if (emit || (funcvi->storage & VS_USED)) {
    // Static inline function is not emitted, but it must output its static variables.
    // Static variables.
    Vector *vars = func->static_vars;
    if (vars != NULL && vars->len > 0) {
      emit_comment(NULL);
      for (int i = 0; i < vars->len; ++i) {
        VarInfo *varinfo = vars->data[i];
        assert(!((varinfo->storage & (VS_EXTERN | VS_ENUM_MEMBER)) ||
                 varinfo->type->kind == TY_FUNC));
        emit_varinfo(fp, varinfo, varinfo->global.init);
        fprintf(fp, "\n");
      }
    }
  }

  if (fnbe == NULL)
    return;
fprintf(stderr, "dump_func_ir: %.*s\n", NAMES(func->ident->ident));
  BBContainer *bbcon = fnbe->bbcon;
  assert(bbcon != NULL);

  tmpValNo = 0;

  const Type *functype = func->type;
  const Type *rettype = functype->func.ret;
  cur_func_rettype = rettype;
  const char *ret_ty_str = get_llvm_ret_type(rettype);
  fprintf(fp, "define %s @%.*s(", ret_ty_str, NAMES(func->ident->ident));
  dump_func_param(fp, functype, true);
  fprintf(fp, ") {\n");

  if (rettype->kind == TY_STRUCT) {
    if (is_small_struct(rettype) && type_size(rettype) > 0) {
      size_t buf_size = type_size(rettype) <= 8 ? 8 : 16;
      fprintf(fp, "\t%%..retval = alloca [%zu x i8], align 8\n", buf_size);
      fprintf(fp, "\tstore %s zeroinitializer, ptr %%..retval\n", ret_ty_str);
    }
  } else if (rettype->kind != TY_VOID) {
    fprintf(fp, "\t%%..retval = alloca %s\n", ret_ty_str);
  }

  RegAlloc *ra = fnbe->ra;

  // Mark VRegs that are assigned multiple times or via IR_MOV as allocated (alloca).
  int vreg_count = ra->vregs->len;
  int *def_count = calloc_or_die(sizeof(int) * vreg_count);
  for (int i = 0; i < bbcon->len; ++i) {
    BB *bb = bbcon->data[i];
    for (int j = 0; j < bb->irs->len; ++j) {
      IR *ir = bb->irs->data[j];
      if (ir->dst != NULL && !(ir->dst->flag & VRF_CONST)) {
        ++def_count[ir->dst->virt];
        if (ir->kind == IR_MOV)
          ir->dst->flag |= _VRF_ALLOCATED;
      }
    }
  }
  for (int i = 0; i < vreg_count; ++i) {
    VReg *vreg = ra->vregs->data[i];
    if (vreg == NULL)
      continue;
    if (def_count[i] >= 2 || (vreg->flag & (VRF_PARAM | VRF_REF | VRF_VOLATILE)))
      vreg->flag |= _VRF_ALLOCATED;
  }

  unsigned char *emitted_alloca = calloc_or_die(vreg_count);
  Vector *stack_vars = new_vector();
  for (int i = 0; i < func->scopes->len; ++i) {
    Scope *scope = func->scopes->data[i];
    for (int j = 0; j < scope->vars->len; ++j) {
      VarInfo *varinfo = scope->vars->data[j];
      if (!is_local_storage(varinfo))
        continue;
      VReg *vreg = varinfo->local.vreg;
      if (vreg == NULL) {
        vec_push(stack_vars, varinfo);
        continue;
      }

      vreg->flag |= _VRF_ALLOCATED;  // Mark.
      emitted_alloca[vreg->virt] = 1;
      fprintf(fp, "\t%%V%d = alloca %s", vreg->virt + 1, get_llvm_type_from_vreg(vreg));
      fprintf(fp, "  ; (flag=%x): %.*s  : ", vreg->flag, NAMES(varinfo->ident->ident));
      print_type(fp, varinfo->type);
      if (vreg->flag & VRF_PARAM) {
        fprintf(fp, ", param(%d)", vreg->reg_param_index);
      }
      fprintf(fp, "\n");

      if (vreg->flag & VRF_PARAM) {
        fprintf(fp, "\tstore %s %%.param.%.*s, ptr %%V%d\n", get_llvm_type_from_vreg(vreg), NAMES(varinfo->ident->ident), vreg->virt + 1);
      }
    }
  }
  for (int i = 0; i < vreg_count; ++i) {
    VReg *vreg = ra->vregs->data[i];
    if (vreg == NULL || !(vreg->flag & _VRF_ALLOCATED) || emitted_alloca[i])
      continue;
    fprintf(fp, "\t%%V%d = alloca %s  ; (tmp)\n", vreg->virt + 1, get_llvm_type_from_vreg(vreg));
  }
  for (int i = 0; i < stack_vars->len; ++i) {
    VarInfo *varinfo = stack_vars->data[i];
    const Type *type = varinfo->type;
    size_t size = type_size(type);
    size_t align = align_size(type);
    if ((varinfo->storage & VS_PARAM) && type->kind == TY_STRUCT) {
      if (is_small_struct(type) && size > 0) {
        size_t buf_size = size <= 8 ? 8 : 16;
        const char *abi_ty = get_llvm_struct_abi_type(type);
        fprintf(fp, "\t%%V%.*s = alloca [%zu x i8], align %zu\n",
                NAMES(varinfo->ident->ident), buf_size, MAX(align, (size_t)8));
        fprintf(fp, "\tstore %s %%.param.%.*s, ptr %%V%.*s\n",
                abi_ty, NAMES(varinfo->ident->ident), NAMES(varinfo->ident->ident));
        continue;
      }
#if !STRUCT_ARG_AS_POINTER
      if (size > 0) {
        fprintf(fp, "\t%%V%.*s = alloca [%zu x i8], align %zu\n",
                NAMES(varinfo->ident->ident), size, align);
        used_memcpy = true;
        fprintf(fp, "\tcall void @llvm.memcpy.p0.p0.i64(ptr %%V%.*s, ptr %%.param.%.*s, i64 %zu, i1 false)\n",
                NAMES(varinfo->ident->ident), NAMES(varinfo->ident->ident), size);
        continue;
      }
#endif
    }
    const Type *elemtype = &tyChar;
    if (type->kind == TY_ARRAY && is_prim_type(type->pa.ptrof))
      elemtype = type->pa.ptrof;
    size_t alloc_size = size;
    if (type->kind == TY_STRUCT && is_small_struct(type) && size > 0)
      alloc_size = size <= 8 ? 8 : 16;
    fprintf(fp, "\t%%V%.*s = alloca [%zu x %s], align %zu  ; ",
            NAMES(varinfo->ident->ident), alloc_size / type_size(elemtype),
            get_llvm_type(elemtype), MAX(align, (size_t)1));
    print_type(fp, varinfo->type);
    fprintf(fp, ", stack-offset=%4d, storage=0x%x\n", varinfo->local.frameinfo->offset, varinfo->storage);
  }
  // fprintf(fp, "VREG: #%d\n", ra->vregs->len);
  // LiveInterval **sorted_intervals = ra->sorted_intervals;
  // if (sorted_intervals != NULL) {
  //   for (int i = 0; i < ra->vregs->len; ++i) {
  //     LiveInterval *li = sorted_intervals[i];
  //     VReg *vreg = ra->vregs->data[li->virt];
  //     if (vreg == NULL)
  //       continue;

  //     switch (li->state) {
  //     case LI_NORMAL:
  //       {
  //         fprintf(fp, "  V%3d (flag=%x): live %3d - %3d", li->virt, vreg->flag, li->start, li->end);
  //         if (keep_virtual_register) {
  //           if (vreg->original != vreg) {
  //             fprintf(fp, ", ");
  //             dump_vvreg(fp, vreg, ra);
  //           }
  //         } else {
  //           char regtype = vreg->flag & VRF_FLONUM ? 'F' : 'R';
  //           fprintf(fp, ", => %c%3d", regtype, li->phys);
  //         }
  //         if (li->occupied_reg_bit != 0)
  //           fprintf(fp, ", occupied=%lx", li->occupied_reg_bit);
  //         fprintf(fp, "\n");
  //       }
  //       break;
  //     case LI_SPILL:
  //       fprintf(fp, "  V%3d (flag=%x): live %3d - %3d (spilled, offset=%d)\n", li->virt, vreg->flag,
  //               li->start, li->end, vreg->frame.offset);
  //       break;
  //     }
  //   }
  // } else if (ra->vreg_table != NULL) {
  //   for (int i = 0; i < ra->original_vreg_count; ++i) {
  //     Vector *vregs = ra->vreg_table[i];
  //     assert(vregs != NULL);
  //     if (vregs->len <= 1)
  //       continue;
  //     fprintf(fp, "  V%3d: #%d [", i, vregs->len);
  //     for (int j = 0; j < vregs->len; ++j) {
  //       VReg *vreg = vregs->data[j];
  //       if (j > 0)
  //         fprintf(fp, ", ");
  //       dump_vreg(fp, vreg, ra);
  //       fprintf(fp, "(%d)", vreg->virt);
  //     }
  //     fprintf(fp, "]\n");
  //   }
  // }

  fprintf(fp, "\n");

  // fprintf(fp, "BB: #%d\n", bbcon->len);
  int nip = 0;
  for (int i = 0; i < bbcon->len; ++i) {
    BB *bb = bbcon->data[i];
    fprintf(fp, "; BB %d\n", i);

    bool fallthrough = false;
    if (i > 0) {
      BB *prevbb = bbcon->data[i - 1];
      if (prevbb->irs->len == 0) {
        fallthrough = true;
      } else {
        IR *lastir = prevbb->irs->data[prevbb->irs->len - 1];
        if (lastir->kind != IR_JMP && lastir->kind != IR_TJMP) {
          fallthrough = true;
        }
      }
    }
    if (i == 0 || fallthrough)
      fprintf(fp, "  br label %%%.*s\n", NAMES(bb->label));

    fprintf(fp, "%.*s: ; ", NAMES(bb->label));
    if (bb->from_bbs->len > 0) {
      fprintf(fp, " from=[");
      for (int j = 0; j < bb->from_bbs->len; ++j) {
        BB *fbb = bb->from_bbs->data[j];
        fprintf(fp, "%s%.*s", (j > 0 ? ", " : ""), NAMES(fbb->label));
      }
      fprintf(fp, "]");
    }
    if (bb->in_regs->len > 0)
      dump_vregs(fp, " in", bb->in_regs, false);
    if (bb->out_regs->len > 0)
      dump_vregs(fp, " out", bb->out_regs, false);
    fprintf(fp, "\n");

    if (i == bbcon->len - 1) {
      assert(bb->irs->len == 0);
      if (strcmp(ret_ty_str, "void") == 0) {
        fprintf(fp, "\tret void\n");
      } else {
        int retValNo = ++tmpValNo;
        fprintf(fp, "\t%%%d = load %s, ptr %%..retval\n", retValNo, ret_ty_str);
        fprintf(fp, "\tret %s %%%d\n", ret_ty_str, retValNo);
      }
      break;
    }

    // if (bb->phis != NULL) {
    //   for (int j = 0; j < bb->phis->len; ++j) {
    //     Phi *phi = bb->phis->data[j];
    //     fprintf(fp, "       \tPHI ");
    //     dump_vreg2(fp, phi->dst, ra);
    //     fprintf(fp, " = {");
    //     for (int i = 0; i < phi->params->len; ++i) {
    //       VReg *vreg = phi->params->data[i];
    //       if (i > 0)
    //         fprintf(fp, ", ");
    //       dump_vreg2(fp, vreg, ra);
    //     }
    //     fprintf(fp, "}\n");
    //   }
    // }

    for (int j = 0; j < bb->irs->len; ++j, ++nip) {
      // fprintf(fp, "\t");
      IR *ir = bb->irs->data[j];
      if (ir->kind == IR_JMP && ir->jmp.cond != COND_ANY) {
        BB *nextbb = bbcon->data[i + 1];
        dir_jmp_cond(fp, ir, ra, nextbb);
        continue;
      }

      (*kIrTable[ir->kind])(fp, ir, ra);
      // dump_ir(fp, ir, ra);
    }
  }
  fprintf(fp, "}\n\n");
}

void do_dump_ir(FILE *fp, Vector *decls) {
  if (decls == NULL)
    return;

  for (int i = 0, len = decls->len; i < len; ++i) {
    Declaration *decl = decls->data[i];
    if (decl == NULL || decl->kind != DCL_DEFUN)
      continue;
    Function *func = decl->defun.func;
    if (!gen_defun(func))
      continue;

    FuncBackend *fnbe = func->extra;
    curfunc = func;
    curra = fnbe->ra;

    optimize(fnbe->ra, fnbe->bbcon);

    curfunc = NULL;
    curra = NULL;

    dump_func_ir(fp, func);
  }
}

static void dump_vars(FILE *fp) {
  for (int i = 0; i < global_scope->vars->len; ++i) {
    VarInfo *varinfo = global_scope->vars->data[i];
    int storage = varinfo->storage;
    // const VarInfo *alias = varinfo->global.alias;
    // if (alias != NULL) {
    //   emit_alias(varinfo, alias);
    //   continue;
    // }
    if (varinfo->type->kind == TY_FUNC) {
      if ((storage & (VS_USED | VS_INLINE)) == VS_USED &&
          varinfo->global.func == NULL) {
        const Name *name = varinfo->ident->ident;
        if (name->bytes >= 10 && strncmp(name->chars, "__llvm_va_", 10) == 0)
          continue;
        const Type *functype = varinfo->type;
        assert(functype->kind == TY_FUNC);
        fprintf(fp, "declare %s @%.*s(", get_llvm_ret_type(functype->func.ret), NAMES(name));
        dump_func_param(fp, functype, false);
        fprintf(fp, ")\n");
      }
      continue;
    }

    if (storage & VS_EXTERN) {
      if (storage & VS_USED) {
        const Name *name = varinfo->ident->ident;
        char *label = quote_label(fmt_name(name));
        fprintf(fp, "@%s = external global i8\n", label);
      }
      continue;
    }
    if ((storage & VS_ENUM_MEMBER) ||
        (storage & (VS_STATIC | VS_USED)) == VS_STATIC)  // Static variable but not used.
      continue;
    emit_varinfo(fp, varinfo, varinfo->global.init);
  }
  fprintf(fp, "\n");
}

void gen_llvm(Vector *decls) {
  FILE *fp = stdout;
  init_emit(fp);

  dump_vars(fp);
  do_dump_ir(fp, decls);

  if (used_va_start)
    fprintf(fp, "declare void @llvm.va_start.p0(ptr)\n");
  if (used_va_end)
    fprintf(fp, "declare void @llvm.va_end.p0(ptr)\n");
  if (used_va_copy)
    fprintf(fp, "declare void @llvm.va_copy.p0(ptr, ptr)\n");
  if (used_memcpy)
    fprintf(fp, "declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)\n");
}

////

static Expr *make_va_ptr(Expr *ap) {
  if (ap->type->kind == TY_ARRAY)
    return ap;
  return make_refer(ap->token, ap);
}

static Expr *make_llvm_va_call(const Token *ident, const char *builtin_name, Type *rettype,
                               Vector *args) {
  Vector *param_types = new_vector();
  for (int i = 0; i < args->len; ++i)
    vec_push(param_types, &tyVoidPtr);
  Type *functype = new_func_type(rettype, param_types, false);
  Expr *func = new_expr_variable(alloc_cname(builtin_name), functype, ident, global_scope);
  return new_expr_funcall(ident, functype, func, args);
}

static Expr *proc_llvm_va_start(const Token *ident) {
  consume(TK_LPAR, "`(' expected");
  Token *token;
  Vector *args = parse_args(&token);
  if (args->len != 2) {
    parse_error(PE_NOFATAL, token, "two arguments expected");
    return new_expr_fixlit(&tyInt, ident, 0);
  }
  Expr *ap = args->data[0];
  Expr *param = args->data[1];
  used_as_value(ap);
  used_as_value(param);

  Vector *call_args = new_vector();
  vec_push(call_args, make_va_ptr(ap));
  return make_llvm_va_call(ident, "__llvm_va_start", &tyVoid, call_args);
}

static Expr *proc_llvm_va_end(const Token *ident) {
  consume(TK_LPAR, "`(' expected");
  Token *token;
  Vector *args = parse_args(&token);
  if (args->len != 1) {
    parse_error(PE_NOFATAL, token, "one argument expected");
    return new_expr_fixlit(&tyInt, ident, 0);
  }
  Expr *ap = args->data[0];
  used_as_value(ap);

  Vector *call_args = new_vector();
  vec_push(call_args, make_va_ptr(ap));
  return make_llvm_va_call(ident, "__llvm_va_end", &tyVoid, call_args);
}

static Expr *proc_llvm_va_copy(const Token *ident) {
  consume(TK_LPAR, "`(' expected");
  Token *token;
  Vector *args = parse_args(&token);
  if (args->len != 2) {
    parse_error(PE_NOFATAL, token, "two arguments expected");
    return new_expr_fixlit(&tyInt, ident, 0);
  }
  Expr *dst = args->data[0];
  Expr *src = args->data[1];
  used_as_value(dst);
  used_as_value(src);

  Vector *call_args = new_vector();
  vec_push(call_args, make_va_ptr(dst));
  vec_push(call_args, make_va_ptr(src));
  return make_llvm_va_call(ident, "__llvm_va_copy", &tyVoid, call_args);
}

static Expr *proc_llvm_va_arg(const Token *ident) {
  consume(TK_LPAR, "`(' expected");
  Expr *ap = parse_assign();
  consume(TK_COMMA, "`,' expected");
  ParsedTypeInfo tinfo;
  Type *type = parse_var_def(NULL, &tinfo);
  consume(TK_RPAR, "`)' expected");
  used_as_value(ap);

  Vector *call_args = new_vector();
  vec_push(call_args, make_va_ptr(ap));
  return make_llvm_va_call(ident, "__llvm_va_arg", type, call_args);
}

static VReg *gen_llvm_va_start(Expr *expr) {
  VReg *ap = gen_expr(expr->funcall.args->data[0]);
  new_ir_va_start(ap);
  return NULL;
}

static VReg *gen_llvm_va_end(Expr *expr) {
  VReg *ap = gen_expr(expr->funcall.args->data[0]);
  new_ir_va_end(ap);
  return NULL;
}

static VReg *gen_llvm_va_copy(Expr *expr) {
  VReg *dst = gen_expr(expr->funcall.args->data[0]);
  VReg *src = gen_expr(expr->funcall.args->data[1]);
  new_ir_va_copy(dst, src);
  return NULL;
}

static VReg *gen_llvm_va_arg(Expr *expr) {
  VReg *ap = gen_expr(expr->funcall.args->data[0]);
  const Type *type = expr->type;
  return new_ir_va_arg(ap, to_vsize(type), to_vflag(type))->dst;
}

static void install_llvm_builtins(void) {
  static BuiltinExprProc p_va_start = &proc_llvm_va_start;
  static BuiltinExprProc p_va_end = &proc_llvm_va_end;
  static BuiltinExprProc p_va_copy = &proc_llvm_va_copy;
  static BuiltinExprProc p_va_arg = &proc_llvm_va_arg;
  add_builtin_expr_ident("__builtin_va_start", &p_va_start);
  add_builtin_expr_ident("__builtin_va_end", &p_va_end);
  add_builtin_expr_ident("__builtin_va_copy", &p_va_copy);
  add_builtin_expr_ident("__builtin_va_arg", &p_va_arg);

  static BuiltinFunctionProc g_va_start = &gen_llvm_va_start;
  static BuiltinFunctionProc g_va_end = &gen_llvm_va_end;
  static BuiltinFunctionProc g_va_copy = &gen_llvm_va_copy;
  static BuiltinFunctionProc g_va_arg = &gen_llvm_va_arg;
  Type *ty_va_fn = new_func_type(&tyVoid, new_vector(), true);
  add_builtin_function("__llvm_va_start", ty_va_fn, &g_va_start, true);
  add_builtin_function("__llvm_va_end", ty_va_fn, &g_va_end, true);
  add_builtin_function("__llvm_va_copy", ty_va_fn, &g_va_copy, true);
  add_builtin_function("__llvm_va_arg", ty_va_fn, &g_va_arg, true);
}

static void init_compiler(Vector *decls) {
  init_lexer();
  init_global();

  // set_fixnum_size(FX_CHAR,  1, 1);
  // set_fixnum_size(FX_SHORT, 2, 2);
  // set_fixnum_size(FX_INT,   4, 4);
  // set_fixnum_size(FX_LONG,  8, 8);
  // set_fixnum_size(FX_LLONG, 8, 8);
  // set_fixnum_size(FX_ENUM,  4, 4);

  install_builtins(decls);
  install_llvm_builtins();
}

static void compile1(FILE *ifp, const char *filename, Vector *decls) {
  set_source_file(ifp, filename);
  parse(decls);
}

int main(int argc, char *argv[]) {
  // enum {
  //   OPT_SSA,
  // };

  static const struct option options[] = {
    // {"-apply-ssa", no_argument, OPT_SSA},

    {NULL},
  };

  int opt;
  while ((opt = optparse(argc, argv, options)) != -1) {
    switch (opt) {
    default: assert(false); break;
    // case OPT_SSA:
    //   {
    //     extern bool apply_ssa;
    //     apply_ssa = true;
    //   }
    //   break;

    case '?':
      fprintf(stderr, "Warning: unknown option: %s\n", argv[optind - 1]);
      break;
    }
  }

  // LLVM requires SSA.
  // extern bool apply_ssa;
  // apply_ssa = true;

  // Compile.
  Vector *toplevel = new_vector();
  init_compiler(toplevel);

  int iarg = optind;
  if (iarg < argc) {
    for (int i = iarg; i < argc; ++i) {
      const char *filename = argv[i];
      FILE *ifp = fopen(filename, "r");
      if (ifp == NULL)
        error("Cannot open file: %s\n", filename);
      compile1(ifp, filename, toplevel);
      fclose(ifp);
    }
  } else {
    compile1(stdin, "*stdin*", toplevel);
  }
  if (compile_error_count != 0)
    exit(1);

  gen_llvm(toplevel);

  return 0;
}
