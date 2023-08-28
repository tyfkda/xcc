#include <assert.h>
#include <inttypes.h>  // PRId64, PRIdPTR
#include <printf.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "codegen.h"
#include "fe_misc.h"
#include "ir.h"
#include "lexer.h"
#include "optimize.h"
#include "parser.h"
#include "regalloc.h"
#include "table.h"
#include "type.h"
#include "util.h"
#include "var.h"

extern bool keep_phi;
static bool keep_virtual_register;

////////////////////////////////////////////////

extern void install_builtins(Vector *decls);

static const char *kSize[] = {".b", ".w", ".d", ""};

static int dump_vvreg(FILE *fp, VReg *vreg) {
  if (vreg->original == vreg) {
    return fprintf(fp, "V%d%s", vreg->virt, kSize[vreg->vsize]);
  } else {
    Vector *versions = curra->vreg_table[vreg->original->virt];
    int version;
    for (version = 0; version < versions->len; ++version) {
      if (versions->data[version] == vreg)
        break;
    }
    assert(version < versions->len);

    char buf[16], *p = buf + sizeof(buf);
    *(--p) = '\0';
    do {
      --version;
      *(--p) = 'a' + (version % 26);
      version /= 26;
    } while (version > 0);
    return fprintf(fp, "v%d%s%s", vreg->original->virt, p, kSize[vreg->vsize]);
  }
}

static int dump_vreg(FILE *fp, VReg *vreg) {
  assert(vreg != NULL);
  if (vreg->flag & VRF_CONST) {
#ifndef __NO_FLONUM
    if (vreg->flag & VRF_FLONUM) {
      return fprintf(fp, "(%gf)", vreg->flonum.value);
    }
#endif
    return fprintf(fp, "(%" PRId64 ")", vreg->fixnum);
  } else if (vreg->phys >= 0) {
    assert(!(vreg->flag & VRF_SPILLED));
    char regtype = 'R';
    if (vreg->flag & VRF_FLONUM)
      regtype = 'F';
    return fprintf(fp, "%c%d%s<v%d>", regtype, vreg->phys, kSize[vreg->vsize], vreg->virt);
  } else {
    return dump_vvreg(fp, vreg);
  }
}

static int dump_vreg2(FILE *fp, VReg *vreg) {
  if (vreg->flag & VRF_SPILLED) {
    return fprintf(fp, "spilled(v%d)", vreg->virt);
  } else {
    return dump_vreg(fp, vreg);
  }
}

static int dump_vregs(FILE *fp, const char *title, Vector *regs, bool newline) {
  int n = fprintf(fp, "%s=[", title);
  for (int i = 0; i < regs->len; ++i) {
    VReg *vreg = regs->data[i];
    n += fprintf(fp, "%s%d", i == 0 ? "" : ",", vreg->virt);
  }
  if (newline)
    n += fprintf(fp, "]\n");
  else
    n += fprintf(fp, "]");
  return n;
}

////////////////////////////////////////////////

#ifdef __GNUC__
#pragma GCC diagnostic push
#endif

#ifndef __APPLE__
#ifdef __GNUC__
#pragma GCC diagnostic ignored "-Wformat"
#pragma GCC diagnostic ignored "-Wformat-extra-args"
#endif

#define FPRINTF  fprintf
#define REGISTER_PRINTF_SPECIFIER  register_printf_specifier
#define UNREGISTER_PRINTF_SPECIFIER(spec)  register_printf_specifier(spec, NULL, NULL)
#define GLUE_PRINTF_ARGINFO_FUNC(specfn)
#else
#include <alloca.h>
static printf_domain_t g_domain;
#define FPRINTF(fp, ...)  fxprintf(fp, g_domain, NULL, __VA_ARGS__)
#define REGISTER_PRINTF_SPECIFIER(spec, render, arginfo)  \
    register_printf_domain_function(g_domain, spec, render, arginfo ## _glue, NULL)
#define UNREGISTER_PRINTF_SPECIFIER(spec)  \
    register_printf_domain_function(g_domain, spec, NULL, NULL, NULL)
#define GLUE_PRINTF_ARGINFO_FUNC(specfn)  \
    static int specfn ## _glue(const struct printf_info *info, size_t n, int *argtypes) { \
        int *psize = alloca(n * sizeof(*psize)); return specfn(info, n, argtypes, psize); }
#endif

static int print_vreg_fn(FILE *stream, const struct printf_info *info, const void *const *args) {
  UNUSED(info);
  VReg *vreg = *((VReg**)args[0]);
  return dump_vreg(stream, vreg);
}

static int print_single_pointer_arginfo(const struct printf_info *info, size_t n, int *argtypes, int *psize) {
  UNUSED(info);
  if (n > 0) {
    argtypes[0] = PA_POINTER;
    psize[0] = sizeof(void*);
  }
  return 1;
}
GLUE_PRINTF_ARGINFO_FUNC(print_single_pointer_arginfo)

////////////////////////////////////////////////

static void dump_ir(FILE *fp, IR *ir) {
  static char *kOps[] = {
    "BOFS", "IOFS", "SOFS", "LOAD", "LOAD_S", "STORE", "STORE_S",
    "ADD", "SUB", "MUL", "DIV", "MOD", "BITAND", "BITOR", "BITXOR", "LSHIFT", "RSHIFT", "COND",
    "NEG", "BITNOT", "CAST", "MOV", "RESULT",
    "JMP", "TJMP", "PUSHARG", "CALL", "SUBSP", "KEEP", "ASM",
  };
  static char *kCond[] = {NULL, "MP", "EQ", "NE", "LT", "LE", "GE", "GT", NULL, "MP", "EQ", "NE", "ULT", "ULE", "UGE", "UGT"};
  static char *kCond2[] = {NULL, "MP", "==", "!=", "<", "<=", ">=", ">", NULL, "MP", "==", "!=", "<", "<=", ">=", ">"};

  switch (ir->kind) {
  case IR_DIV:
  case IR_MOD:
    fprintf(fp, "%s\t", kOps[ir->kind]);
    break;
  case IR_JMP:
    fprintf(fp, "J%s\t", kCond[ir->jmp.cond]);
    break;
  case IR_RESULT:
    if (ir->opr1 == NULL)  // No effect: suppress output.
      return;
    // Fallthrough
  default:
    assert(0 <= ir->kind && ir->kind <= IR_ASM);
    fprintf(fp, "%s\t", kOps[ir->kind]);
    break;
  }

  static const char *kOpStr[] = {
    [IR_ADD] = "+", [IR_SUB] = "-", [IR_MUL] = "*", [IR_DIV] = "/", [IR_MOD] = "%",
    [IR_BITAND] = "&", [IR_BITOR] = "|", [IR_BITXOR] = "^", [IR_LSHIFT] = "<<", [IR_RSHIFT] = ">>",
    [IR_NEG] = "-", [IR_BITNOT] = "~",
  };
  switch (ir->kind) {
  case IR_BOFS:   { int64_t offset = ir->bofs.frameinfo->offset + ir->bofs.offset; FPRINTF(fp, "%R = &[rbp %c %" PRId64 "]\n", ir->dst, offset >= 0 ? '+' : '-', offset > 0 ? offset : -offset); } break;
  case IR_IOFS:   FPRINTF(fp, "%R = &%.*s", ir->dst, NAMES(ir->iofs.label)); if (ir->iofs.offset != 0) { int64_t offset = ir->iofs.offset; fprintf(fp, " %c %" PRId64, offset >= 0 ? '+' : '-', offset > 0 ? offset : -offset); } fprintf(fp, "\n"); break;
  case IR_SOFS:   FPRINTF(fp, "%R = &[rsp %c %" PRId64 "]\n", ir->dst, ir->opr1->fixnum >= 0 ? '+' : '-', ir->opr1->fixnum > 0 ? ir->opr1->fixnum : -ir->opr1->fixnum); break;
  case IR_LOAD:   FPRINTF(fp, "%R = [%R", ir->dst, ir->opr1); if (ir->load.offset != 0) fprintf(fp, " %+" PRId64, ir->load.offset); fprintf(fp, "]\n"); break;
  case IR_LOAD_S: FPRINTF(fp, "%R = [v%d]\n", ir->dst, ir->opr1->virt); break;
  case IR_STORE:  FPRINTF(fp, "[%R] = %R\n", ir->opr2, ir->opr1); break;
  case IR_STORE_S:FPRINTF(fp, "[v%d] = %R\n", ir->opr2->virt, ir->opr1); break;
  case IR_ADD: case IR_SUB: case IR_MUL: case IR_DIV: case IR_MOD:
  case IR_BITAND: case IR_BITOR: case IR_BITXOR: case IR_LSHIFT: case IR_RSHIFT:
    FPRINTF(fp, "%R = %R %s %R\n", ir->dst, ir->opr1, kOpStr[ir->kind], ir->opr2);
    break;
  case IR_COND:   FPRINTF(fp, "%R = ", ir->dst); if (ir->cond.kind != COND_ANY && ir->cond.kind != COND_NONE) FPRINTF(fp, "%R %s %R", ir->opr1, kCond2[ir->cond.kind], ir->opr2); fprintf(fp, "\n"); break;
  case IR_NEG: case IR_BITNOT:
    FPRINTF(fp, "%R = %s%R\n", ir->dst, kOpStr[ir->kind], ir->opr1); break;
  case IR_CAST:   FPRINTF(fp, "%R = %R\n", ir->dst, ir->opr1); break;
  case IR_MOV:    FPRINTF(fp, "%R = %R\n", ir->dst, ir->opr1); break;
  case IR_RESULT: if (ir->dst != NULL) { FPRINTF(fp, "%R = ", ir->dst); } FPRINTF(fp, "%R\n", ir->opr1); break;
  case IR_JMP:    if (ir->jmp.cond != COND_ANY && ir->jmp.cond != COND_NONE) {FPRINTF(fp, "%R, %R, ", ir->opr1, ir->opr2);} fprintf(fp, "%.*s\n", NAMES(ir->jmp.bb->label)); break;
  case IR_TJMP:
    FPRINTF(fp, "%R", ir->opr1);
    for (size_t i = 0; i < ir->tjmp.len; ++i)
      fprintf(fp, "%s%.*s", i == 0 ? ", [" : ", ", NAMES(((BB*)ir->tjmp.bbs[i])->label));
    fprintf(fp, "]");
    if (ir->opr2 != NULL)
      FPRINTF(fp, " (tmp=%R)", ir->opr2);
    fprintf(fp, "\n");
    break;
  case IR_PUSHARG: FPRINTF(fp, "%d, %R\n", ir->pusharg.index, ir->opr1); break;
  case IR_CALL:
    if (ir->dst != NULL) { FPRINTF(fp, "%R = ", ir->dst); }
    if (ir->call->label != NULL) {
      fprintf(fp, "%.*s", NAMES(ir->call->label));
    } else {
      FPRINTF(fp, "*%R", ir->opr1);
    }
    fprintf(fp, "(args=#%d)\n", ir->call->reg_arg_count);
    break;
  case IR_SUBSP:  FPRINTF(fp, "%R\n", ir->opr1); break;
  case IR_KEEP:
    if (ir->dst != NULL) { FPRINTF(fp, "dst:%R, ", ir->dst); }
    if (ir->opr1 != NULL) {
      FPRINTF(fp, "%R", ir->opr1);
      if (ir->opr2 != NULL) {
        FPRINTF(fp, ", %R", ir->opr2);
      }
    }
    fprintf(fp, "\n");
    break;
  case IR_ASM:
    {
      if (ir->dst != NULL) {
        FPRINTF(fp, "%R = ", ir->dst);
      }
      fprintf(fp, "[\n");
      Vector *templates = ir->asm_.templates;
      for (int i = 0; i < templates->len; i += 2) {
        const char *str = templates->data[i];
        fputs(str, fp);
        if (i + 1 < templates->len) {
          uintptr_t index = (uintptr_t)templates->data[i + 1];
          fprintf(fp, "%%%" PRIdPTR, index);
        }
      }
      fprintf(fp, "]\n");
    }
    break;
  }
}

static void dump_func_ir(Function *func) {
  FuncBackend *fnbe = func->extra;
  if (fnbe == NULL)
    return;
  BBContainer *bbcon = fnbe->bbcon;
  assert(bbcon != NULL);

  FILE *fp = stdout;
  fprintf(fp, "### %.*s\n\n", NAMES(func->ident->ident));

  fprintf(fp, "params and locals:\n");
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
      fprintf(fp, "  V%3d (flag=%x): %.*s  : ", vreg->virt, vreg->flag, NAMES(varinfo->ident->ident));
      print_type(fp, varinfo->type);
      fprintf(fp, "\n");
    }
  }
  for (int i = 0; i < stack_vars->len; ++i) {
    VarInfo *varinfo = stack_vars->data[i];
    fprintf(fp, "  stack (offset=%4d, size=%zu): %.*s  : ", varinfo->local.frameinfo->offset,
            type_size(varinfo->type), NAMES(varinfo->ident->ident));
    print_type(fp, varinfo->type);
    fprintf(fp, ", storage=0x%x\n", varinfo->storage);
  }

  RegAlloc *ra = fnbe->ra;
  fprintf(fp, "VREG: #%d\n", ra->vregs->len);
  LiveInterval **sorted_intervals = ra->sorted_intervals;
  if (sorted_intervals != NULL) {
    for (int i = 0; i < ra->vregs->len; ++i) {
      LiveInterval *li = sorted_intervals[i];
      VReg *vreg = ra->vregs->data[li->virt];
      if (vreg == NULL)
        continue;

      switch (li->state) {
      case LI_NORMAL:
        {
          fprintf(fp, "  V%3d (flag=%x): live %3d - %3d", li->virt, vreg->flag, li->start, li->end);
          if (keep_virtual_register) {
            if (vreg->original != vreg) {
              fprintf(fp, ", ");
              dump_vvreg(fp, vreg);
            }
          } else {
            char regtype = vreg->flag & VRF_FLONUM ? 'F' : 'R';
            fprintf(fp, ", => %c%3d", regtype, li->phys);
          }
          if (li->occupied_reg_bit != 0)
            fprintf(fp, ", occupied=%lx", li->occupied_reg_bit);
          fprintf(fp, "\n");
        }
        break;
      case LI_SPILL:
        fprintf(fp, "  V%3d (flag=%x): live %3d - %3d (spilled, offset=%d)\n", li->virt, vreg->flag,
                li->start, li->end, vreg->frame.offset);
        break;
      }
    }
  } else if (ra->vreg_table != NULL) {
    for (int i = 0; i < ra->original_vreg_count; ++i) {
      Vector *vregs = ra->vreg_table[i];
      assert(vregs != NULL);
      if (vregs->len <= 1)
        continue;
      fprintf(fp, "  V%3d: #%d [", i, vregs->len);
      for (int j = 0; j < vregs->len; ++j) {
        VReg *vreg = vregs->data[j];
        if (j > 0)
          fprintf(fp, ", ");
        dump_vreg(fp, vreg);
        fprintf(fp, "(%d)", vreg->virt);
      }
      fprintf(fp, "]\n");
    }
  }

  fprintf(fp, "BB: #%d\n", bbcon->len);
  int nip = 0;
  for (int i = 0; i < bbcon->len; ++i) {
    BB *bb = bbcon->data[i];
    fprintf(fp, "// BB %d\n", i);
    fprintf(fp, "%.*s:", NAMES(bb->label));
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

    if (bb->phis != NULL) {
      for (int j = 0; j < bb->phis->len; ++j) {
        Phi *phi = bb->phis->data[j];
        fprintf(fp, "       \tPHI ");
        dump_vreg2(fp, phi->dst);
        fprintf(fp, " = {");
        for (int i = 0; i < phi->params->len; ++i) {
          VReg *vreg = phi->params->data[i];
          if (i > 0)
            fprintf(fp, ", ");
          dump_vreg2(fp, vreg);
        }
        fprintf(fp, "}\n");
      }
    }

    for (int j = 0; j < bb->irs->len; ++j, ++nip) {
      fprintf(fp, "%6d|\t", nip);
      IR *ir = bb->irs->data[j];
      dump_ir(fp, ir);
    }
  }
  fprintf(fp, "\n");
}

void do_dump_ir(Vector *decls) {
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

    if (!keep_phi) {
      prepare_register_allocation(func);
      // tweak_irs(fnbe);
      analyze_reg_flow(fnbe->bbcon);

      alloc_physical_registers(fnbe->ra, fnbe->bbcon);
      if (!keep_virtual_register)
        map_virtual_to_physical_registers(fnbe->ra);
      detect_living_registers(fnbe->ra, fnbe->bbcon);

      alloc_stack_variables_onto_stack_frame(func);
    }

    dump_func_ir(func);

    curfunc = NULL;
    curra = NULL;
  }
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
}

static void compile1(FILE *ifp, const char *filename, Vector *decls) {
  set_source_file(ifp, filename);
  parse(decls);
}

int main(int argc, char *argv[]) {
  enum {
    OPT_KEEP_VIRTUAL_REGISTER = 128,
    OPT_KEEP_PHI,
    OPT_SSA,
  };

  static const struct option options[] = {
    {"-keep-virtual", no_argument, OPT_KEEP_VIRTUAL_REGISTER},
    {"-keep-phi", no_argument, OPT_KEEP_PHI},
    {"-apply-ssa", no_argument, OPT_SSA},

    {NULL},
  };

  int opt;
  while ((opt = optparse(argc, argv, options)) != -1) {
    switch (opt) {
    default: assert(false); break;
    case OPT_KEEP_VIRTUAL_REGISTER:
      keep_virtual_register = true;
      break;

    case OPT_KEEP_PHI:
      keep_phi = true;
      break;

    case OPT_SSA:
      {
        extern bool apply_ssa;
        apply_ssa = true;
      }
      break;

    case '?':
      fprintf(stderr, "Warning: unknown option: %s\n", argv[optind - 1]);
      break;
    }
  }

#ifdef __APPLE__
  g_domain = new_printf_domain();
  if (g_domain == NULL) {
    fprintf(stderr, "new_printf_domain failed\n");
    return 1;
  }
#endif
  REGISTER_PRINTF_SPECIFIER('R', print_vreg_fn, print_single_pointer_arginfo);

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

  do_dump_ir(toplevel);

  UNREGISTER_PRINTF_SPECIFIER('R');
#ifdef __APPLE__
  free_printf_domain(g_domain);
#endif

  return 0;
}

#ifdef __GNUC__
#pragma GCC diagnostic pop
#endif
