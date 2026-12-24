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

void arch_skip_instruction(os_context_t *context)
{
    uint32_t trap_instruction = *(uint32_t *)OS_CONTEXT_PC(context);
    unsigned code = ARM64_TRAP_CODE(trap_instruction);
    OS_CONTEXT_PC(context) += 4;
    switch (code)
    {
    case trap_Error:
    case trap_Cerror:
        skip_internal_error(context);
    default:
        break;
    }
}

unsigned char *arch_internal_error_arguments(os_context_t *context)
{
    return (unsigned char *)OS_CONTEXT_PC(context);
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
    THREAD_JIT_WP(0);
    unsigned int *ptr = (unsigned int *)pc;
    unsigned int result = *ptr;

    *ptr = ARM64_ENCODE_TRAP(trap_Breakpoint);

    os_flush_icache((os_vm_address_t) pc, sizeof(unsigned int));
    THREAD_JIT_WP(1);

    return result;
}

void arch_remove_breakpoint(void *pc, unsigned int orig_inst)
{
    THREAD_JIT_WP(0);
    *(unsigned int *) pc = orig_inst;

    os_flush_icache((os_vm_address_t) pc, sizeof(unsigned int));
    THREAD_JIT_WP(1);
}

#define N_BIT 31
#define Z_BIT 30
#define C_BIT 29
#define V_BIT 28

static bool
condition_holds(os_context_t *context, unsigned int cond)
{
    int flags = *os_context_flags_addr(context);
    bool result;
    // Evaluate base condition (ignoring the inversion bit).
    switch (cond >> 1) {
    case 0b000:
      result = (flags >> Z_BIT) & 1;
      break;
    case 0b001:
      result = (flags >> C_BIT) & 1;
      break;
    case 0b010:
      result = (flags >> N_BIT) & 1;
      break;
    case 0b011: result = (flags >> V_BIT) & 1;
      break;
    case 0b100:
      result = ((flags >> C_BIT) & 1) && !((flags >> Z_BIT) & 1);
      break;
    case 0b101:
      result = ((flags >> N_BIT) & 1) == ((flags >> V_BIT) & 1);
      break;
    case 0b110:
      result = ((flags >> N_BIT) & 1) == ((flags >> V_BIT) & 1) && !((flags >> Z_BIT) & 1);
      break;
    default:
      result = 1;
      break;
    }

    // Condition flag values in the set '111x' indicate always true.
    // Otherwise, invert condition if the low bit is set.
    if ((cond & 0b1) && (cond != 0b1111))
        result = !result;

    return result;
}

static sword_t sign_extend(uword_t word, int n_bits) {
  return (sword_t)(word<<(N_WORD_BITS-n_bits)) >> (N_WORD_BITS-n_bits);
}

#define BREAKPOINT_TEMP_REG reg_NL9

/* In order to do the displaced instruction, we do the following:
 *
 * - For instructions which depend on the current PC, such as
 *   PC-relative loads or branch instructions, we try to simulate the
 *   instruction directly and continue execution normally.
 *
 * - Otherwise, we copy the instruction into a trampoline which
 *   branches back to the right place and continue execution at the
 *   trampoline.
 */
void arch_do_displaced_inst(os_context_t *context, unsigned int orig_inst)
{
    unsigned int *pc = (unsigned int *)OS_CONTEXT_PC(context);
    unsigned int *next_pc = pc;

    if ((orig_inst >> 24) == 0b01010100) {
        // Cond branch
        if (condition_holds(context, orig_inst & 0b1111))
            next_pc += sign_extend((orig_inst >> 5) & ((1 << 19)-1), 19);
        else
            next_pc += 1;
    }
    else if (((orig_inst >> 26) & 0b11111) == 0b000101) {
        // Uncond branch: B, BL
        if ((orig_inst >> 31) & 1) { // BL
            *os_context_register_addr(context, reg_LR) = (uword_t)(pc + 1);
        }
        next_pc += sign_extend(orig_inst & ((1 << 26)-1), 26);
    }
    else if (((orig_inst >> 25) & 0b1111111) == 0b1101011) {
        int rt;
        bool link = false;
        // Uncond branch register
        switch ((orig_inst >> 21) & 0b1111) {
        case 0b00: // BR
            rt = (orig_inst >> 5) & 0b11111;
            break;
        case 0b01: // BLR
            rt = (orig_inst >> 5) & 0b11111;
            link = true;
            break;
        case 0b10: // RET
            rt = reg_LR;
            break;
        default:
            lose("Unrecognized instruction.");
            break;
        }
        // Read the target register before clobbering LR in the case
        // of BLR LR.
        next_pc = (unsigned int*)*os_context_register_addr(context, rt);
        if (link)
            *os_context_register_addr(context, reg_LR) = (uword_t)(pc + 1);
    }
    else if (((orig_inst >> 25) & 0b111111) == 0b011010) {
        // CBZ
        bool op = (orig_inst >> 24) & 0b1;
        int size = (orig_inst >> 31) & 0b1;
        int offset = sign_extend((orig_inst >> 5) & ((1 << 19)-1), 19);
        int rt = orig_inst & 0b11111;
        uword_t val = (*os_context_register_addr(context, rt));
        if (!size) {
            val &= 0xFFFFFFFF;
        }
        if ((!val) ^ op)
            next_pc += offset;
        else
            next_pc += 1;
    }
    else if (((orig_inst >> 25) & 0b111111) == 0b011011) {
        // TBZ
        bool b5 = (orig_inst >> 31) & 0b1;
        bool op = (orig_inst >> 24) & 0b1;
        int b40 = (orig_inst >> 19) & 0b11111;
        int bit_pos = (b5 << 5) | b40;
        int offset = sign_extend((orig_inst >> 5) & ((1 << 14)-1), 14);
        int rt = orig_inst & 0b11111;
        if (((*os_context_register_addr(context, rt) >> bit_pos) & 0b1) == op)
            next_pc += offset;
        else
            next_pc += 1;
    }
    else if (((orig_inst >> 24) & 0b111111) == 0b011000) {
        // LDR (literal)
        int opc = (orig_inst >> 30) & 0b11;
        int rt = orig_inst & 0b11111;
        int offset = sign_extend((orig_inst >> 5) & ((1 << 19)-1), 19);
        unsigned int *new_pc = pc + offset;

        if (opc == 0b01)
            *os_context_register_addr(context, rt) = *((uint64_t *)new_pc);
        else if (opc == 0b00)
            *os_context_register_addr(context, rt) = *((uint32_t *)new_pc);
        else if (opc == 0b10)
            *os_context_register_addr(context, rt) = *((int32_t *)new_pc);

        next_pc += 1;
    }
    else if (((orig_inst >> 24) & 0b111111) == 0b011100) {
        // SIMD LDR (literal)
        int opc = (orig_inst >> 30) & 0b11;
        int rt = orig_inst & 0b11111;
        int offset = sign_extend((orig_inst >> 5) & ((1 << 19)-1), 19);
        unsigned int *new_pc = pc + offset;

        if (opc == 0b00) {
            *os_context_float_register_addr(context, rt) = *((uint32_t *)new_pc);
        }
        else if (opc == 0b01) {
            *os_context_float_register_addr(context, rt) = *((uint64_t *)new_pc);
        }
        else if (opc == 0b10) {
            memcpy(os_context_float_register_addr(context, rt), new_pc, 16);
        }
        else {
            lose("Unsupported SIMD/FP LDR (literal) variant: %x", orig_inst);
        }

        next_pc += 1;
    }
    else if (((orig_inst >> 24) & 0b11111) == 0b10000) {
        // ADR(P)
        bool op = (orig_inst >> 31) & 0b1;
        int rd = orig_inst & 0b11111;
        int imm = sign_extend(((orig_inst >> 3) & 0x1FFFFC) | ((orig_inst >> 29) & 3), 21);
        if (op) // ADRP
            *os_context_register_addr(context, rd) = ((uword_t)pc & ~(uword_t)0xFFF) + ((sword_t)imm << 12);
        else // ADR
            *os_context_register_addr(context, rd) = (uword_t)pc + imm;
        next_pc += 1;
    }
    else {
        // Do orig_inst by copying it into a trampoline.
        size_t size = GETPAGESIZE;

        // Allocate the thread-local trampoline on-demand.
        struct thread *th = get_sb_vm_thread();
        unsigned int *trampoline = (unsigned int*)th->breakpoint_misc;

        if (!trampoline) {
#ifdef WIN32
          trampoline = VirtualAlloc(NULL, size, MEM_COMMIT | MEM_RESERVE, PAGE_READWRITE);
#else
          trampoline = mmap(NULL, size,
                            PROT_READ | PROT_WRITE,
                            MAP_PRIVATE | MAP_ANONYMOUS,
                            -1, 0);
#endif
          th->breakpoint_misc = trampoline;
        }
        else
          os_protect((os_vm_address_t)trampoline, size, OS_VM_PROT_READ | OS_VM_PROT_WRITE);

        unsigned int *inst_ptr = trampoline;
        unsigned int inst;

        next_pc += 1;

        *inst_ptr++ = orig_inst;

        /*
          ldr reg,=address
          br  reg
          address
        */

        // ldr reg, =address
        inst = 0x58000000 | 2 << 5 | BREAKPOINT_TEMP_REG;
        *inst_ptr++ = inst;

        // br reg
        inst = 0xD61F0000 | BREAKPOINT_TEMP_REG << 5;
        *inst_ptr++ = inst;

        // address
        UNALIGNED_STORE64(inst_ptr, (uword_t)next_pc);
        inst_ptr += 2;
        OS_CONTEXT_PC(context) = (uword_t)trampoline;
        os_flush_icache((os_vm_address_t) trampoline, (char*) inst_ptr - (char*)trampoline);
        os_protect((os_vm_address_t)trampoline, size, OS_VM_PROT_READ | OS_VM_PROT_EXECUTE);
        return;
    }

    // If we get here, the instruction has been simulated and we just continue execution at the next pc.
    OS_CONTEXT_PC(context) = (uword_t)next_pc;
}

void
arch_handle_breakpoint(os_context_t *context)
{
    handle_breakpoint(context);
}

void
arch_handle_fun_end_breakpoint(os_context_t *context)
{
    OS_CONTEXT_PC(context) = (uword_t) handle_fun_end_breakpoint(context);
}


#if !defined(WIN32) && !defined(LISP_FEATURE_UDF_BREAKPOINTS)
static void
sigtrap_handler(int signal, siginfo_t *siginfo, os_context_t *context)
{
    uint32_t trap_instruction = *(uint32_t *)OS_CONTEXT_PC(context);
    if (!ARM64_TRAP_P(trap_instruction)) {
        lose("Unrecognized trap instruction %08x in sigtrap_handler() (PC: %p)",
             trap_instruction, (void*)OS_CONTEXT_PC(context));
    }

    handle_trap(context, ARM64_TRAP_CODE(trap_instruction));
}
#endif

void sigill_handler(int signal, siginfo_t *siginfo, os_context_t *context);

#if !defined(LISP_FEATURE_DARWIN) && !defined(WIN32)
void
sigill_handler(int signal, siginfo_t *siginfo, os_context_t *context) {
#ifdef LISP_FEATURE_UDF_BREAKPOINTS
    uint32_t trap_instruction = *(uint32_t *)OS_CONTEXT_PC(context);
    if (ARM64_TRAP_P(trap_instruction)) {
        handle_trap(context, ARM64_TRAP_CODE(trap_instruction));
        return;
    }
#endif
    fake_foreign_function_call(context);
    lose("Unhandled SIGILL at %p.", (void*)OS_CONTEXT_PC(context));
}
#endif

void arch_install_interrupt_handlers()
{
#ifndef WIN32
#ifndef LISP_FEATURE_UDF_BREAKPOINTS
    ll_install_handler(SIGTRAP, sigtrap_handler);
#endif
    ll_install_handler(SIGILL, sigill_handler);
#else
    // Interrupt handlers are installed in win32-os.c
#endif
}


/* Linkage tables
 *
 * Linkage entry size is 16, because we need 2 instructions and an 8 byte address.
 */

#define LINKAGE_TEMP_REG reg_NL9

void arch_write_linkage_table_entry(int index, void *target_addr, int datap)
{
  THREAD_JIT_WP(0);
  /*
    address
    ldr reg,=address
    br  reg
  */

  const unsigned int entries_per_group = 16;
  unsigned int major_index = (unsigned int)index / entries_per_group;
  unsigned int minor_index = (unsigned int)index % entries_per_group;
  char* group_base = (major_index * entries_per_group * ALIEN_LINKAGE_TABLE_ENTRY_SIZE)
                     + (char*)ALIEN_LINKAGE_SPACE_START;
  char* data = group_base + minor_index * N_WORD_BYTES;
  *(uword_t*)data = (uword_t)target_addr;
  uint32_t* inst_ptr = (void*)(group_base + entries_per_group * N_WORD_BYTES
                               + minor_index * 8);
  if (datap) {
      inst_ptr[0] = inst_ptr[1] = 0xD503201F; // NOP
  } else {
      int disp = (int)(data - (char*)inst_ptr) / 4; // -32 words (-128 bytes)
      inst_ptr[0] = 0x58000000u | ((uint32_t)(disp & 0x7ffff) << 5)
                    | LINKAGE_TEMP_REG;                    // ldr reg, [pc, -128]
      inst_ptr[1] = 0xD61F0000u | (LINKAGE_TEMP_REG << 5); // br reg
      os_flush_icache((os_vm_address_t)inst_ptr, 8);
  }
  THREAD_JIT_WP(1);
}

void gcbarrier_patch_code(void* where, int nbits)
{
    // Patch in the 'imms' value for UBFM
    unsigned* pc = where;
    unsigned int mask = ~0x0000FC00; // 6 bits at position 10
    *pc = (*pc & mask) | ((GENCGC_CARD_SHIFT + nbits - 1) << 10);
}

os_vm_address_t coreparse_alloc_space(int space_id, int attr,
                                      os_vm_address_t addr, os_vm_size_t size)
{
    __attribute__((unused)) long extra_request = 0;
#ifdef LISP_FEATURE_IMMOBILE_SPACE
    if (space_id == IMMOBILE_TEXT_CORE_SPACE_ID) {
        extra_request = ALIEN_LINKAGE_SPACE_SIZE;
        size += extra_request;
        addr -= extra_request; // try to put text space start where expected
    }
#endif

#ifdef LISP_FEATURE_SB_SAFEPOINT
    if (space_id == STATIC_CORE_SPACE_ID) {
      // Allocate space for the safepoint page.
      addr -= BACKEND_PAGE_BYTES;
      size += BACKEND_PAGE_BYTES;
    }
#endif

    if (size == 0) return addr;

    addr = os_alloc_gc_space(space_id, attr, addr, size);

    if (!addr)
        lose("Can't allocate %#"OBJ_FMTX" bytes for space %d", size, space_id);

#ifdef LISP_FEATURE_SB_SAFEPOINT
    if (space_id == STATIC_CORE_SPACE_ID) {
        addr += BACKEND_PAGE_BYTES;
    }
#endif

#ifdef LISP_FEATURE_IMMOBILE_SPACE
    if (space_id == IMMOBILE_TEXT_CORE_SPACE_ID) {
      ALIEN_LINKAGE_SPACE_START = (uword_t)addr;
      // TEXT_SPACE actually starts after ALIEN_LINKAGE_SPACE
      TEXT_SPACE_START = (uword_t)addr + extra_request;
      addr += extra_request;
    }
#endif
    return addr;
}

#ifdef _WIN32
/* Windows ARM64 (LLP64): unsigned long is 32-bit, and __uint128_t
   passing via registers differs from the Lisp alien-funcall ABI.
   Take hi/lo as separate 64-bit args to match the Lisp transform. */
uint64_t sb_udivmodti4(uint64_t lo, uint64_t hi, uint64_t y, uint64_t *rem) {
    __uint128_t x = ((__uint128_t)hi << 64) | lo;
    if (rem)
        *rem = x % y;
    return x / y;
}
#else
long sb_udivmodti4(__uint128_t x, unsigned long y, unsigned long *rem) {
    if (rem)
        *rem = x % y;
    return x / y;
}
#endif
