#ifndef _SPARC_LINUX_OS_H
#define _SPARC_LINUX_OS_H

#include <string.h>

typedef struct sigcontext os_context_t;
typedef unsigned int os_context_register_t;

/* KLUDGE: The kernel should save the local and in registers of the
 * interrupted code in its stack frame, and restore them from
 * there. However, qemu in user-space emulation of sparc has a bug and
 * saves them only in the signal frame, which is also where the
 * handler's caller reloads them from, and sigreturn leaves them
 * alone. So copy them from there and back. */
static inline void *interrupted_window(os_context_t *context)
{
    return (void *) context->si_regs.u_regs[14];
}
static inline void *signal_frame_window(os_context_t *context)
{
    /* struct rt_signal_frame32 starts with the window in a stack frame of
     * 96 bytes, and a siginfo_t */
    return (char *) context - 128 - 96;
}

static inline os_context_t *arch_os_get_context(void **void_context)
{
    asm volatile ("ta 0x03"); /* ta ST_FLUSH_WINDOWS */
    os_context_t *context = (os_context_t *) (*void_context);
    memcpy(interrupted_window(context), signal_frame_window(context), 64);
    return context;
}

#define arch_os_leave_handler(context) \
    memcpy(signal_frame_window(context), interrupted_window(context), 64)

unsigned long os_context_fp_control(os_context_t *context);
void os_restore_fp_control(os_context_t *context);

#define OS_CONTEXT_PC(context) context->si_regs.pc

#endif /* _SPARC_LINUX_OS_H */
