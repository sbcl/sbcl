/* -*- Mode: C -*- */

struct displaced_inst {
    unsigned int copy, trap;
    uword_t pc, next_pc;
    sigset_t sigmask;
};

static void
execute_copy(os_context_t *context, unsigned int orig_inst, unsigned int trap,
             uword_t next_pc)
{
    struct thread *th = get_sb_vm_thread();
    struct displaced_inst *inst = th->breakpoint_misc;
    if (!inst) {
        inst = (void*)os_alloc_gc_space(ALIEN_LINKAGE_TABLE_CORE_SPACE_ID, MOVABLE,
                                        0, os_reported_page_size);
        if (!inst) lose("can't allocate memory for a breakpoint");
        th->breakpoint_misc = inst;
    }

    /* Until the copy has been executed, the code must not move and no handler
     * may run into another breakpoint. */
    block_blockable_signals(0);
    THREAD_JIT_WP(0);
    inst->copy = orig_inst;
    inst->trap = trap;
    inst->pc = OS_CONTEXT_PC(context);
    inst->next_pc = next_pc;
    sigcopyset(&inst->sigmask, os_context_sigmask_addr(context));
    THREAD_JIT_WP(1);
    os_flush_icache((os_vm_address_t)inst, 2 * sizeof(unsigned int));
    sigaddset_blockable(os_context_sigmask_addr(context));
    OS_CONTEXT_PC(context) = (uword_t)&inst->copy;
#ifdef ARCH_HAS_NPC_REGISTER
    *os_context_npc_addr(context) = (uword_t)&inst->trap;
#endif
}

void
arch_handle_after_breakpoint(os_context_t *context)
{
    struct displaced_inst *inst = get_sb_vm_thread()->breakpoint_misc;
    OS_CONTEXT_PC(context) = inst->next_pc;
#ifdef ARCH_HAS_NPC_REGISTER
    /* The target, if the copy is a branch and was taken. */
    *os_context_npc_addr(context) += inst->next_pc - (uword_t)&inst->trap;
#endif
    sigcopyset(os_context_sigmask_addr(context), &inst->sigmask);
}

bool
arch_finish_displaced_inst(os_context_t *context, int signal)
{
    struct thread *th = get_sb_vm_thread();
    struct displaced_inst *inst = th ? th->breakpoint_misc : 0;
    if (!inst || OS_CONTEXT_PC(context) != (uword_t)&inst->copy) return 0;

    OS_CONTEXT_PC(context) = inst->pc;
#ifdef ARCH_HAS_NPC_REGISTER
    *os_context_npc_addr(context) = inst->next_pc;
#endif
    sigcopyset(os_context_sigmask_addr(context), &inst->sigmask);
    /* The handler of a trap reads the code around it, so put it back. */
    if (signal == SIGTRAP || signal == SIGILL)
        arch_remove_breakpoint((void*)inst->pc, inst->copy);
    return 0;
}
