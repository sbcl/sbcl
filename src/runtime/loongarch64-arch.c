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
#include <stdio.h>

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
#include "pseudo-atomic.h"
#include <unistd.h>

#define BREAK_INST 0x002A0000
#define BREAK_MASK 0xFFFF8000

void arch_skip_instruction(os_context_t *context)
{
    OS_CONTEXT_PC(context) += 4;
}

unsigned char *arch_internal_error_arguments(os_context_t *context)
{
    return (unsigned char *)(OS_CONTEXT_PC(context) + 4);
}

bool arch_pseudo_atomic_atomic(struct thread *thread) {
    return get_pseudo_atomic_atomic(thread);
}

void arch_set_pseudo_atomic_interrupted(struct thread *thread) {
    set_pseudo_atomic_interrupted(thread);
}

void arch_clear_pseudo_atomic_interrupted(struct thread *thread) {
    clear_pseudo_atomic_interrupted(thread);
}

unsigned int arch_install_breakpoint(void *pc)
{
    unsigned int *ptr = (unsigned int *)pc;
    unsigned int result = *ptr;

    *ptr = BREAK_INST | trap_Breakpoint;

    os_flush_icache((os_vm_address_t) ptr, sizeof(unsigned int));
    return result;
}

void arch_remove_breakpoint(void *pc, unsigned int orig_inst)
{
    *(unsigned int *) pc = orig_inst;
    os_flush_icache((os_vm_address_t) pc, sizeof(unsigned int));
}

static inline sword_t sign_extend(uword_t value, int n_bits)
{
    int shift = N_WORD_BITS - n_bits;
    return (sword_t)(value << shift) >> shift;
}

static inline uword_t context_reg(os_context_t *context, int reg)
{
    return reg ? *os_context_register_addr(context, reg) : 0;
}

static inline void set_context_reg(os_context_t *context, int reg, uword_t value)
{
    if (reg) *os_context_register_addr(context, reg) = value;
}

/* Execute the instruction a breakpoint replaced, at its own address
 * if it depends on it, and continue after it. */
void arch_do_displaced_inst(os_context_t *context, unsigned int orig_inst)
{
    uword_t pc = OS_CONTEXT_PC(context);
    uword_t next_pc = pc + 4;
    int rd = orig_inst & 0x1f;
    uword_t rj = context_reg(context, orig_inst >> 5 & 0x1f);
    uword_t offs16 = (orig_inst >> 10 & 0xffff) << 2;
    uword_t offs21 = ((orig_inst & 0x1f) << 16 | (orig_inst >> 10 & 0xffff)) << 2;
    uword_t offs26 = ((orig_inst & 0x3ff) << 16 | (orig_inst >> 10 & 0xffff)) << 2;
    uword_t si20 = orig_inst >> 5 & 0xfffff;
    bool taken = false;

    switch (orig_inst >> 26) {
    case 0x10: /* BEQZ */
        if (rj == 0) next_pc = pc + sign_extend(offs21, 23);
        break;
    case 0x11: /* BNEZ */
        if (rj != 0) next_pc = pc + sign_extend(offs21, 23);
        break;
    case 0x12: /* BCEQZ, BCNEZ */
        lose("Can't step over a branch on a floating-point condition");
    case 0x13: /* JIRL */
        set_context_reg(context, rd, pc + 4);
        next_pc = rj + sign_extend(offs16, 18);
        break;
    case 0x15: /* BL */
        set_context_reg(context, 1, pc + 4);
        /* fall through */
    case 0x14: /* B */
        next_pc = pc + sign_extend(offs26, 28);
        break;
    case 0x16: case 0x17: case 0x18: case 0x19: case 0x1a: case 0x1b: {
        uword_t rd_value = context_reg(context, rd);
        switch (orig_inst >> 26) {
        case 0x16: taken = rj == rd_value; break; /* BEQ */
        case 0x17: taken = rj != rd_value; break; /* BNE */
        case 0x18: taken = (sword_t)rj < (sword_t)rd_value; break; /* BLT */
        case 0x19: taken = (sword_t)rj >= (sword_t)rd_value; break; /* BGE */
        case 0x1a: taken = rj < rd_value; break; /* BLTU */
        case 0x1b: taken = rj >= rd_value; break; /* BGEU */
        }
        if (taken) next_pc = pc + sign_extend(offs16, 18);
        break;
    }
    default:
        switch (orig_inst >> 25) {
        case 0x0c: /* PCADDI */
            set_context_reg(context, rd, pc + sign_extend(si20 << 2, 22));
            break;
        case 0x0d: /* PCALAU12I */
            set_context_reg(context, rd,
                            (pc + sign_extend(si20 << 12, 32)) & ~(uword_t)0xfff);
            break;
        case 0x0e: /* PCADDU12I */
            set_context_reg(context, rd, pc + sign_extend(si20 << 12, 32));
            break;
        case 0x0f: /* PCADDU18I */
            set_context_reg(context, rd, pc + sign_extend(si20 << 18, 38));
            break;
        default: {
            /* Execute it in a trampoline, whose trap continues at the
             * address after it. */
            size_t size = getpagesize();
            struct thread *th = get_sb_vm_thread();
            unsigned int *trampoline = th->breakpoint_misc;

            if (!trampoline) {
                trampoline = mmap(NULL, size, PROT_READ | PROT_WRITE,
                                  MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
                if (trampoline == MAP_FAILED)
                    lose("Can't allocate a page for breakpoints");
                th->breakpoint_misc = trampoline;
            } else
                os_protect((os_vm_address_t)trampoline, size,
                           OS_VM_PROT_READ | OS_VM_PROT_WRITE);
            trampoline[0] = orig_inst;
            trampoline[1] = BREAK_INST | trap_AfterBreakpoint;
            *(uword_t *)&trampoline[2] = next_pc;
            os_flush_icache((os_vm_address_t)trampoline,
                            2 * sizeof(unsigned int) + sizeof(uword_t));
            os_protect((os_vm_address_t)trampoline, size,
                       OS_VM_PROT_READ | OS_VM_PROT_EXECUTE);
            next_pc = (uword_t)trampoline;
        }
        }
    }
    OS_CONTEXT_PC(context) = next_pc;
}

void
arch_handle_after_breakpoint(os_context_t *context)
{
    OS_CONTEXT_PC(context) = *(uword_t *)(OS_CONTEXT_PC(context) + 4);
}

void
arch_handle_breakpoint(os_context_t *context)
{
    handle_breakpoint(context);
}

void
arch_handle_fun_end_breakpoint(os_context_t *context)
{
    OS_CONTEXT_PC(context) = (uword_t)handle_fun_end_breakpoint(context);
}

void
arch_handle_single_step_trap(os_context_t *context, int trap)
{
    handle_single_step_trap(context, trap, reg_LEXENV);
    arch_skip_instruction(context);
}


static void
sigtrap_handler(int signal, siginfo_t *info, os_context_t *context)
{

    uint32_t trap_instruction = *(uint32_t *)OS_CONTEXT_PC(context);
    unsigned code = trap_instruction & 0xFF;

    if ((trap_instruction & BREAK_MASK) != BREAK_INST) {
        lose("Unrecognized trap instruction %08x in sigtrap_handler()",
             trap_instruction);
    }

    handle_trap(context, code);
}

void
arch_install_interrupt_handlers(void)
{
    ll_install_handler(SIGTRAP, sigtrap_handler);
}

#define LINKAGE_TEMP_REG reg_LIP


void arch_write_linkage_table_entry(int index, void *target_addr, int datap)
{
    // allocate successive entries downward
    char *reloc_addr =
        (char*)ALIEN_LINKAGE_SPACE_END - (index + 1) * ALIEN_LINKAGE_TABLE_ENTRY_SIZE;

    if (datap) {
      *(unsigned long *)reloc_addr = (unsigned long)target_addr;
      return;
    }
    int* inst_ptr;
    unsigned inst;

    inst_ptr = (int*) reloc_addr;

#ifndef LISP_FEATURE_64_BIT
    /*
      lui   reg, %hi(address)
      jr    reg, %lo(address)
    */
    unsigned int addr = (unsigned int)target_addr;
    unsigned int hi = ((addr + 0x800) >> 12);
    int lo = addr - (hi << 12);

    inst = 0x16000000 | LINKAGE_TEMP_REG | hi << 5;
    *inst_ptr++ = inst;

    inst = 0x4C000000 | LINKAGE_TEMP_REG << 5 | lo << 10;
    *inst_ptr++ = inst;
#else
    /*
      pcaddu12i reg, 0
      load reg, 12(reg)
      jirl  reg
      address
    */

    inst = 0x1C000000 | LINKAGE_TEMP_REG;
    *inst_ptr++ = inst;

    inst = 0x28C00000 | LINKAGE_TEMP_REG << 5 | LINKAGE_TEMP_REG | 12 << 10;
    *inst_ptr++ = inst;

    inst = 0x4C000000  | LINKAGE_TEMP_REG << 5;
    *inst_ptr++ = inst;

    *(unsigned long *)inst_ptr++ = (unsigned long)target_addr;
#endif

    os_flush_icache((os_vm_address_t) reloc_addr, (char*) inst_ptr - reloc_addr);
}

lispobj call_into_lisp(lispobj fun, lispobj *args, int nargs) {
    return ((lispobj(*)(lispobj, lispobj *, int, struct thread*))SYMBOL(CALL_INTO_LISP)->value)
      (fun, args, nargs, get_sb_vm_thread());
}
