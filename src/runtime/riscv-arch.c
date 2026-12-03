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

void arch_skip_instruction(os_context_t *context)
{
    /* KLUDGE: Other platforms check for trap codes and skip inlined
     * trap/error parameters.  We should too. */
    OS_CONTEXT_PC(context) += 8;
}

unsigned char *arch_internal_error_arguments(os_context_t *context)
{
    return (unsigned char*)(OS_CONTEXT_PC(context) + 5);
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

/* Traps are an EBREAK followed by a word with the trap code, but a
 * breakpoint has only the word of the instruction it replaces, all
 * Lisp instructions being 32 bits wide: there it is a C.EBREAK with
 * the code in the other half of the word. */
#define EBREAK 0x00100073
#define C_EBREAK 0x9002

unsigned int arch_install_breakpoint(void *pc)
{
    unsigned int *ptr = (unsigned int *)pc;
    unsigned int result = *ptr;

    *ptr = C_EBREAK | trap_Breakpoint << 16;
    os_flush_icache((os_vm_address_t)ptr, sizeof(unsigned int));
    return result;
}

void arch_remove_breakpoint(void *pc, unsigned int orig_inst)
{
    *(unsigned int *)pc = orig_inst;
    os_flush_icache((os_vm_address_t)pc, sizeof(unsigned int));
}

static inline sword_t sign_extend(uword_t value, int n_bits)
{
    int shift = N_WORD_BITS - n_bits;
    return (sword_t)(value << shift) >> shift;
}

/* Register 0 of the context is the pc, not the zero register. */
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
    int rd = (orig_inst >> 7) & 0x1f;
    uword_t rs1 = context_reg(context, (orig_inst >> 15) & 0x1f);
    uword_t rs2 = context_reg(context, (orig_inst >> 20) & 0x1f);

    switch (orig_inst & 0x7f) {
    case 0x6f: /* JAL */
        set_context_reg(context, rd, pc + 4);
        next_pc = pc + sign_extend((orig_inst >> 31 & 1) << 20
                                   | (orig_inst >> 12 & 0xff) << 12
                                   | (orig_inst >> 20 & 1) << 11
                                   | (orig_inst >> 21 & 0x3ff) << 1,
                                   21);
        break;
    case 0x67: /* JALR */
        set_context_reg(context, rd, pc + 4);
        next_pc = (rs1 + sign_extend(orig_inst >> 20, 12)) & ~(uword_t)1;
        break;
    case 0x63: { /* BEQ, BNE, BLT, BGE, BLTU, BGEU */
        bool taken;
        switch (orig_inst >> 12 & 7) {
        case 0: taken = rs1 == rs2; break;
        case 1: taken = rs1 != rs2; break;
        case 4: taken = (sword_t)rs1 < (sword_t)rs2; break;
        case 5: taken = (sword_t)rs1 >= (sword_t)rs2; break;
        case 6: taken = rs1 < rs2; break;
        case 7: taken = rs1 >= rs2; break;
        default: lose("Unknown branch instruction %08x", orig_inst);
        }
        if (taken)
            next_pc = pc + sign_extend((orig_inst >> 31 & 1) << 12
                                       | (orig_inst >> 7 & 1) << 11
                                       | (orig_inst >> 25 & 0x3f) << 5
                                       | (orig_inst >> 8 & 0xf) << 1,
                                       13);
        break;
    }
    case 0x17: /* AUIPC */
        set_context_reg(context, rd, pc + sign_extend(orig_inst & 0xfffff000, 32));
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
        trampoline[1] = C_EBREAK | trap_AfterBreakpoint << 16;
        *(uword_t *)&trampoline[2] = next_pc;
        os_flush_icache((os_vm_address_t)trampoline,
                        2 * sizeof(unsigned int) + sizeof(uword_t));
        os_protect((os_vm_address_t)trampoline, size,
                   OS_VM_PROT_READ | OS_VM_PROT_EXECUTE);
        next_pc = (uword_t)trampoline;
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
    OS_CONTEXT_PC(context) = (long) handle_fun_end_breakpoint(context);
}

void
arch_handle_single_step_trap(os_context_t *context, int trap)
{
    unsigned char register_offset =
      *((unsigned char *)(OS_CONTEXT_PC(context)) + 5);
    handle_single_step_trap(context, trap, register_offset);
    arch_skip_instruction(context);
}

int riscv_user_emulation;

static void
sigtrap_handler(int signal, siginfo_t *info, os_context_t *context)
{
    uint32_t trap_instruction = *(uint32_t *)OS_CONTEXT_PC(context);

    static int sigaction_workaround;
    if (riscv_user_emulation && !sigaction_workaround) {
        sigset_t curmask;
        thread_sigmask(SIG_BLOCK, 0, &curmask);
        if (*(unsigned long int*)&curmask == 0) {
            char msg[] = "WARNING: broken sigaction() workaround enabled\n";
            ignore_value(write(2, msg, sizeof msg-1));
            sigaction_workaround = 1;
        } else {
            sigaction_workaround = -1;
        }
    }
    if (sigaction_workaround == 1) thread_sigmask(SIG_BLOCK, &blockable_sigset, 0);

    unsigned char code;
    if (trap_instruction == EBREAK)
        code = *((unsigned char *)(4 + OS_CONTEXT_PC(context)));
    else if ((trap_instruction & 0xffff) == C_EBREAK)
        code = trap_instruction >> 16;
    else
        lose("Unrecognized trap instruction %08x in sigtrap_handler()",
             trap_instruction);

    handle_trap(context, code);
}

void
arch_install_interrupt_handlers(void)
{
    ll_install_handler(SIGTRAP, sigtrap_handler);
}

/* Linkage tables
 *
 * Linkage entry size is 8 or 20, because we need 2 instructions for the 32-bit case and we need 3 instructions and an 8 byte address in the 64-bit case.
 */

#define LINKAGE_TEMP_REG reg_LIP // Lisp needs to save before entry.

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

    inst = 0x37 | LINKAGE_TEMP_REG << 7 | hi << 12;
    *inst_ptr++ = inst;

    inst = 0x67 | LINKAGE_TEMP_REG << 15 | lo << 20;
    *inst_ptr++ = inst;
#else
    /*
      auipc reg, 0
      load reg, 12(reg)
      jr  reg
      address
    */

    inst = 0x17 | LINKAGE_TEMP_REG << 7;
    *inst_ptr++ = inst;

    inst = 0x3 | LINKAGE_TEMP_REG << 7 | WORD_SHIFT << 12 | LINKAGE_TEMP_REG << 15 | 12 << 20;
    *inst_ptr++ = inst;

    inst = 0x67 | LINKAGE_TEMP_REG << 15;
    *inst_ptr++ = inst;

    *(unsigned long *)inst_ptr++ = (unsigned long)target_addr;
#endif

    os_flush_icache((os_vm_address_t) reloc_addr, (char*) inst_ptr - reloc_addr);
}

lispobj call_into_lisp(lispobj fun, lispobj *args, int nargs) {
    return ((lispobj(*)(lispobj, lispobj *, int, struct thread*))SYMBOL(CALL_INTO_LISP)->value)
      (fun, args, nargs, get_sb_vm_thread());
}
