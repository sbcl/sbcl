/*
 * This software is part of the SBCL system. See the README file for
 * more information.
 *
 * This software is derived from the CMUCL system, which was
 * written at Carnegie Mellon University and released into the
 * public domain. The software is in the public domain and is
 * provided with absolutely no warranty. See the COPYING and CREDITS
 * files for more information.
 */

#include "genesis/sbcl.h"
#include "runtime.h"
#include "arch.h"
#include "globals.h"
#include "os.h"
#include "lispregs.h"
#include <signal.h>
#include "interrupt.h"
#include "interr.h"
#include "breakpoint.h"

void arch_skip_instruction(os_context_t *context)
{
    /* KLUDGE: Other platforms check for trap codes and skip inlined
     * trap/error parameters.  We should too. */
    OS_CONTEXT_PC(context) += 4;
}

unsigned char *arch_internal_error_arguments(os_context_t *context)
{
    return (unsigned char *)(OS_CONTEXT_PC(context) + 5);
}

bool arch_pseudo_atomic_atomic(struct thread __attribute__((unused)) *thread) {
    return SYMBOL(PSEUDO_ATOMIC_ATOMIC)->value != NIL;
}

void arch_set_pseudo_atomic_interrupted(struct thread __attribute__((unused)) *thread)
{
    SYMBOL(PSEUDO_ATOMIC_INTERRUPTED)->value = (lispobj)do_pending_interrupt;
}

void arch_clear_pseudo_atomic_interrupted(struct thread __attribute__((unused)) *thread)
{
    SYMBOL(PSEUDO_ATOMIC_INTERRUPTED)->value = 0;
}

#define BREAKPOINT_INST       0xE1200070 /* BKPT #0 */
#define AFTER_BREAKPOINT_INST 0xE1200071 /* BKPT #1 */

unsigned int arch_install_breakpoint(void *pc)
{
    unsigned int *ptr = (unsigned int *)pc;
    unsigned int result = *ptr;

    *ptr = BREAKPOINT_INST;

    os_flush_icache((os_vm_address_t) pc, sizeof(unsigned int));

    return result;
}

void arch_remove_breakpoint(void *pc, unsigned int orig_inst)
{
    *(unsigned int *) pc = orig_inst;

    os_flush_icache((os_vm_address_t) pc, sizeof(unsigned int));
}

#define N_BIT 31
#define Z_BIT 30
#define C_BIT 29
#define V_BIT 28

/* The condition flags of the interrupted context. */
static unsigned int
os_context_flags(os_context_t *context)
{
#ifdef LISP_FEATURE_LINUX
    return context->uc_mcontext.arm_cpsr;
#else
    lose("Reading the condition flags is not implemented.");
    return 0;
#endif
}

static bool
condition_holds(os_context_t *context, unsigned int cond)
{
    unsigned int flags = os_context_flags(context);
    unsigned int result;

    switch (cond >> 1) {
    case 0: /* EQ / NE */
        result = (flags >> Z_BIT) & 1;
        break;
    case 1: /* CS / CC */
        result = (flags >> C_BIT) & 1;
        break;
    case 2: /* MI / PL */
        result = (flags >> N_BIT) & 1;
        break;
    case 3: /* VS / VC */
        result = (flags >> V_BIT) & 1;
        break;
    case 4: /* HI / LS */
        result = ((flags >> C_BIT) & 1) && !((flags >> Z_BIT) & 1);
        break;
    case 5: /* GE / LT */
        result = ((flags >> N_BIT) & 1) == ((flags >> V_BIT) & 1);
        break;
    case 6: /* GT / LE */
        result = (((flags >> N_BIT) & 1) == ((flags >> V_BIT) & 1))
            && !((flags >> Z_BIT) & 1);
        break;
    case 7: /* AL */
        result = 1;
        break;
    }
    return cond & 1 ? !result : result;
}

/* The value an instruction reads from a register. */
static uword_t
operand(os_context_t *context, int reg)
{
    return reg == 15 ? OS_CONTEXT_PC(context) + 8
        : (uword_t)*os_context_register_addr(context, reg);
}

#include "displaced-inst.inc"

void arch_do_displaced_inst(os_context_t *context, unsigned int orig_inst)
{
    unsigned int *pc = (unsigned int *)OS_CONTEXT_PC(context);
    uword_t next_pc = (uword_t)(pc + 1);
    int rn = (orig_inst >> 16) & 0xF, rd = (orig_inst >> 12) & 0xF;

    if ((orig_inst & 0x0F000000) == 0x0A000000) {
        /* Branch and branch with link. */
        if (condition_holds(context, orig_inst >> 28))
            next_pc = (uword_t)pc + 8
                + (sword_t)((orig_inst & 0x00FFFFFF) << 2);
        if (orig_inst & 0x01000000) /* BL */
            *os_context_register_addr(context, reg_LR) = (uword_t)(pc + 1);
    }
    else if ((orig_inst & 0x0FFFFFF0) == 0x012FFF10) {
        /* BX Rm */
        if (condition_holds(context, orig_inst >> 28))
            next_pc = *os_context_register_addr(context, orig_inst & 0xF) & ~1u;
    }
    else if ((orig_inst & 0x0FFFFFF0) == 0x012FFF30) {
        /* BLX Rm */
        if (condition_holds(context, orig_inst >> 28)) {
            uword_t target =
                *os_context_register_addr(context, orig_inst & 0xF) & ~1u;
            *os_context_register_addr(context, reg_LR) = (uword_t)(pc + 1);
            next_pc = target;
        }
    }
    else if ((orig_inst & 0x0F100000) == 0x05100000     /* LDR Rd, [Rn, #imm] */
             && (rn == 15 || rd == 15)
             && condition_holds(context, orig_inst >> 28)) {
        /* One whose condition does not hold leaves the pc at the next
         * instruction. */
        uword_t imm = orig_inst & 0xFFF;
        uword_t addr = operand(context, rn) + (orig_inst & 0x00800000 ? imm : -imm);
        uword_t value = orig_inst & 0x00400000
            ? *(unsigned char *)addr : *(uword_t *)addr;
        if (rd == 15)
            next_pc = value & ~1u;
        else
            *os_context_register_addr(context, rd) = value;
    }
    else if (((orig_inst & 0x0FF00000) == 0x02800000     /* ADD Rd, Rn, #imm */
              || (orig_inst & 0x0FF00000) == 0x02400000) /* SUB Rd, Rn, #imm */
             && (rn == 15 || rd == 15)
             && condition_holds(context, orig_inst >> 28)) {
        /* Functions use the pc in data processing instructions only
         * to compute addresses and to jump to functions. */
        unsigned int rotate = (orig_inst >> 7) & 0x1E;
        uword_t imm = orig_inst & 0xFF;
        if (rotate)
            imm = imm >> rotate | imm << (32 - rotate);
        uword_t value = operand(context, rn) + (orig_inst & 0x00800000 ? imm : -imm);
        if (rd == 15)
            next_pc = value & ~1u;
        else
            *os_context_register_addr(context, rd) = value;
    }
    else {
        execute_copy(context, orig_inst, AFTER_BREAKPOINT_INST, next_pc);
        return;
    }

    /* An instruction interpreted in place: continue after it. */
    OS_CONTEXT_PC(context) = (uword_t)next_pc;
}

void
arch_handle_breakpoint(os_context_t *context)
{
    if (*(unsigned int *)OS_CONTEXT_PC(context) == AFTER_BREAKPOINT_INST)
        arch_handle_after_breakpoint(context);
    else
        handle_breakpoint(context);
}




/* Linkage tables
 *
 * Linkage entry size is 16, because we need 4 instructions.
 */

#define LINKAGE_TEMP_REG        reg_NFP

void arch_write_linkage_table_entry(int index, void *target_addr, int datap)
{
  // allocate successive entries downward
  char *reloc_addr =
      (char*)ALIEN_LINKAGE_SPACE_END - (index + 1) * ALIEN_LINKAGE_TABLE_ENTRY_SIZE;
  if (datap) {
    *(unsigned long *)reloc_addr = (unsigned long)target_addr;
    return;
  }
  /*
    ldr reg, [pc, #4]
    bx  reg
    nop
    address

    BX is needed for thumb interworking, without it it could take just two words with
    ldr pc, [pc, #-4]
    address
  */
  int* inst_ptr;
  unsigned inst;

  inst_ptr = (int*) reloc_addr;

  // ldr reg, [pc, #4]
  inst = 0xe59f0000 | LINKAGE_TEMP_REG << 12 | 4;
  *inst_ptr++ = inst;

  // bx reg
  inst = 0xe12fff10 | LINKAGE_TEMP_REG;
  *inst_ptr++ = inst;

  // nop aka mov r0, r0
  inst = 0xe1a00000;
  *inst_ptr++ = inst;

  // address
  *inst_ptr++ = (int)target_addr;

  os_flush_icache((os_vm_address_t) reloc_addr, (char*) inst_ptr - reloc_addr);
}
