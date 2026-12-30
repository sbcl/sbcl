/* -*- Mode: C -*- */

char* memory_fault_emulation_trap;
void gcbarrier_patch_code(void* where, int nbits)
{
    UNALIGNED_STORE32(where, ((1U<<nbits)-1));
}

#define MAX_INST_LENGTH 15
#define TRACE_FLAG 0x100
#define BREAKPOINT_SIZE 2 // with the kind of trap

struct displaced_inst {
#ifdef CANNOT_GET_TO_SINGLE_STEP_FLAG
    unsigned char set_trace_flag[9];
#endif
    unsigned char copy[MAX_INST_LENGTH + BREAKPOINT_SIZE - 1];
    uword_t pc;
    unsigned int replaced;
    sigset_t sigmask;
#ifdef LISP_FEATURE_X86_64
    int base;
    uword_t base_value;
#endif
};

static unsigned char *skip_prefixes(unsigned char *inst)
{
    while (*inst == 0xF0 || *inst == 0xF2 || *inst == 0xF3 // LOCK, REP
           || (*inst & 0xE7) == 0x26 || (*inst & 0xFC) == 0x64) // segment, size
        ++inst;
    return inst;
}

static bool relative_branch_p(unsigned char *inst)
{
    inst = skip_prefixes(inst);
    return (*inst & 0xF0) == 0x70 // Jcc
        || (*inst == 0x0F && (inst[1] & 0xF0) == 0x80)
        || (*inst & 0xFC) == 0xE0 // LOOP, JRCXZ
        || *inst == 0xE8 || *inst == 0xE9 || *inst == 0xEB; // CALL, JMP
}

#ifdef LISP_FEATURE_X86_64
/* Return the size of the immediate operand of an instruction, or -1 if the
 * instruction has no ModRM byte.  MAP is the opcode map, REG the reg field of the
 * ModRM byte and OPERAND_SIZE the size of a full immediate operand. */
static int immediate_size(int map, int opcode, int reg, int operand_size)
{
    switch (map) {
    case 0:
        switch (opcode) {
        case 0x69: case 0x81: case 0xC7:
            return operand_size;
        case 0x6B: case 0x80: case 0x83: case 0xC0: case 0xC1: case 0xC6:
            return 1;
        case 0xF6: // only TEST has an immediate operand
            return reg < 2 ? 1 : 0;
        case 0xF7:
            return reg < 2 ? operand_size : 0;
        case 0x63: case 0x84 ... 0x8F: case 0xD0 ... 0xD3: case 0xD8 ... 0xDF:
        case 0xFE: case 0xFF:
            return 0;
        default:
            return opcode < 0x40 && (opcode & 7) < 4 ? 0 : -1;
        }
    case 1:
        switch (opcode) {
        case 0x70 ... 0x73: case 0xA4: case 0xAC: case 0xBA: case 0xC2:
        case 0xC4 ... 0xC6:
            return 1;
        case 0x05 ... 0x0B: case 0x30 ... 0x37: case 0x77: case 0x80 ... 0x8F:
        case 0xA0 ... 0xA2: case 0xA8 ... 0xAA: case 0xC8 ... 0xCF:
            return -1;
        default:
            return 0;
        }
    case 3:
        return 1;
    default:
        return 0;
    }
}

/* If the copy has an operand that is addressed relative to the pc, address it
 * relative to a register that the instruction doesn't use. */
static void replace_pc_in_address(struct displaced_inst *inst, os_context_t *context)
{
    unsigned char *p = skip_prefixes(inst->copy);
    int operand_size = memchr(inst->copy, 0x66, p - inst->copy) ? 2 : 4;
    int map = 0, vex = -1;

    inst->base = -1;
    if ((*p & 0xF0) == 0x40) { // REX
        if (*p & 8) operand_size = 4;
        ++p;
    }
    switch (*p) {
    case 0x0F:
        map = p[1] == 0x38 ? 2 : p[1] == 0x3A ? 3 : 1;
        p += map == 1 ? 1 : 2;
        break;
    case 0xC5: map = 1;           vex = p[1]; p += 2; break; // VEX
    case 0xC4: map = p[1] & 0x1F; vex = p[2]; p += 3; break;
    case 0x62: map = p[1] & 7;    vex = p[2]; p += 4; break; // EVEX
    }
    int opcode = *p++;
    int reg = (*p >> 3) & 7;
    int immediate = immediate_size(map, opcode, reg, operand_size);
    if (immediate < 0 || (*p & 0xC7) != 5) return;

    int vex_reg = (~vex >> 3) & 7; // 0 without VEX
    int base = reg_RDI;
    while (base == reg || base == vex_reg) --base; // RSI, RBP
    *p = 0x80 | (reg << 3) | base;
    inst->base = base;
    inst->base_value = *os_context_register_addr(context, base);
    *os_context_register_addr(context, base) =
        inst->pc + (p + 5 - inst->copy) + immediate;
}
#endif

static void execute_copy(struct displaced_inst *inst, os_context_t *context)
{
#ifdef LISP_FEATURE_X86_64
    replace_pc_in_address(inst, context);
#endif
#ifdef CANNOT_GET_TO_SINGLE_STEP_FLAG
    // pushf; or dword ptr [esp], 0x100; popf
    memcpy(inst->set_trace_flag, "\x9C\x81\x0C\x24\x00\x01\x00\x00\x9D", 9);
    *os_context_flags_addr(context) &= ~TRACE_FLAG;
    OS_CONTEXT_PC(context) = (uword_t)inst->set_trace_flag;
#else
    *os_context_flags_addr(context) |= TRACE_FLAG;
    OS_CONTEXT_PC(context) = (uword_t)inst->copy;
#endif
}

void
arch_do_displaced_inst(os_context_t *context, unsigned int orig_inst)
{
    int opcode = orig_inst & 0xFF;
    if (opcode == 0xCC || opcode == 0xCE || (orig_inst & 0xFFFF) == UD2_INST) {
        /* The handler of a trap reads the bytes after it, so put it back. */
        arch_remove_breakpoint((void*)OS_CONTEXT_PC(context), orig_inst);
        return;
    }

    struct thread *th = get_sb_vm_thread();
    struct displaced_inst *inst = th->breakpoint_misc;
    if (!inst) {
        inst = (void*)os_alloc_gc_space(0, MOVABLE, 0, os_reported_page_size);
        if (!inst) lose("can't allocate memory for a breakpoint");
        th->breakpoint_misc = inst;
    }

    /* Until the copy has been executed, the code must not move and no handler
     * may run into another breakpoint. */
    block_blockable_signals(0);
    sigcopyset(&inst->sigmask, os_context_sigmask_addr(context));
    sigaddset_blockable(os_context_sigmask_addr(context));

    inst->pc = OS_CONTEXT_PC(context);
    inst->replaced = BREAKPOINT_SIZE;
    memcpy(inst->copy, (void*)inst->pc, sizeof inst->copy);
    arch_remove_breakpoint(inst->copy, orig_inst);
    execute_copy(inst, context);
}

bool
arch_finish_displaced_inst(os_context_t *context, int signal)
{
    bool trace_trap = signal == SIGTRAP;
    struct thread *th = get_sb_vm_thread();
    struct displaced_inst *inst = th ? th->breakpoint_misc : 0;
    if (!inst || !inst->pc) return 0;

    uword_t copy = (uword_t)inst->copy;
    uword_t offset = OS_CONTEXT_PC(context) - copy;
    bool relative_branch = relative_branch_p(inst->copy);

    if (!trace_trap) {
        if (OS_CONTEXT_PC(context) - (uword_t)inst >= sizeof *inst) return 0;
        OS_CONTEXT_PC(context) = inst->pc;
    } else if (offset < inst->replaced && !relative_branch) {
        inst->pc += offset;
        inst->replaced -= offset;
        memmove(inst->copy, inst->copy + offset, sizeof inst->copy - offset);
        execute_copy(inst, context);
        return 1;
    } else {
        uword_t displacement = inst->pc - copy;
        uword_t *sp = (uword_t*)*os_context_sp_addr(context);
        if (offset <= MAX_INST_LENGTH || relative_branch)
            OS_CONTEXT_PC(context) += displacement;
        // the return address of a call
        if (*sp - copy <= MAX_INST_LENGTH) *sp += displacement;
    }
#ifdef LISP_FEATURE_X86_64
    if (inst->base >= 0)
        *os_context_register_addr(context, inst->base) = inst->base_value;
#endif
    *os_context_flags_addr(context) &= ~TRACE_FLAG;
    sigcopyset(os_context_sigmask_addr(context), &inst->sigmask);
    inst->pc = 0;
    return trace_trap;
}
