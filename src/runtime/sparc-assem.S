#ifdef __linux__
// Mark the object as not requiring an executable stack.
.section .note.GNU-stack,"",%progbits
#endif

#define _ASM

#include "lispregs.h"
#include "genesis/sbcl.h"
#include "genesis/static-symbols.h"
#include "genesis/thread.h"

#define load(sym, reg) \
        sethi %hi(sym), reg; ld [reg+%lo(sym)], reg

#define BEGIN_PSEUDO_ATOMIC stb reg_NULL, [reg_THREAD+THREAD_PSEUDO_ATOMIC_BITS_OFFSET]
#define END_PSEUDO_ATOMIC(temp) \
 stb reg_ZERO, [reg_THREAD+THREAD_PSEUDO_ATOMIC_BITS_OFFSET] ; \
 ldub [reg_THREAD+THREAD_PSEUDO_ATOMIC_BITS_OFFSET+2], temp ; \
 andcc temp, temp, reg_ZERO ; \
 tne PSEUDO_ATOMIC_TRAP

	.seg    "text"
        .global call_into_c
call_into_c:
        /* Build a lisp stack frame */
        mov     reg_CFP, reg_OCFP
        mov     reg_CSP, reg_CFP
        add     reg_CSP, 32, reg_CSP
        st      reg_OCFP, [reg_CFP]
	st	reg_LIP, [reg_CFP+4]
        st      reg_CODE, [reg_CFP+8]

        /* Turn on pseudo-atomic. */
	BEGIN_PSEUDO_ATOMIC

        /* Store LISP state */
        st      reg_BSP, [reg_THREAD+THREAD_BINDING_STACK_POINTER_OFFSET]
        st      reg_CSP, [reg_THREAD+THREAD_CONTROL_STACK_POINTER_OFFSET]
        st      reg_CFP, [reg_THREAD+THREAD_CONTROL_FRAME_POINTER_OFFSET]

        /* No longer in Lisp. */
        st      reg_CSP, [reg_THREAD+THREAD_FFCALL_ACTIVE_P_OFFSET]

        /* Were we interrupted? */
	END_PSEUDO_ATOMIC(reg_L0)

        /* Into C we go. */
        call    reg_CFUNC
        nop

	/*
	 * Note: C calling conventions (32-bit) say that %o0 and %o1
	 * are used to return function results.  In particular 64-bit
	 * results are in %o0 (hi) and %o1 (low).
	 */

        /* Re-establish NIL */
        set     NIL, reg_NULL
	load(all_threads, reg_THREAD)

	/* Atomic. */
	BEGIN_PSEUDO_ATOMIC

        /* No longer in foreign function call. */
        st      reg_ZERO, [reg_THREAD+THREAD_FFCALL_ACTIVE_P_OFFSET]

        /* Load the rest of lisp state. */
        ld      [reg_THREAD+THREAD_BINDING_STACK_POINTER_OFFSET], reg_BSP
        ld      [reg_THREAD+THREAD_CONTROL_STACK_POINTER_OFFSET], reg_CSP
        ld      [reg_THREAD+THREAD_CONTROL_FRAME_POINTER_OFFSET], reg_CFP

	/* Get the return address back. */
	ld	[reg_CFP+4], reg_LIP
	ld	[reg_CFP+8], reg_CODE

        /* No longer atomic. */
	END_PSEUDO_ATOMIC(reg_NL2)

        /* Reset the lisp stack. */
        /* Note: OCFP is in one of the locals, it gets preserved across C. */
        mov     reg_CFP, reg_CSP
        mov     reg_OCFP, reg_CFP

        /* And back into lisp. */
        ret
        nop

	.text
	.global sparc_flush_icache
sparc_flush_icache:
        add %o0,%o1,%o2
1:      iflush %o0			! flush instruction cache
        add %o0,8,%o0
        cmp %o0,%o2
        blt 1b
        nop
	retl				! return from leaf routine
        nop
