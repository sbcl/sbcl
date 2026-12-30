/*
 * very-low-level utilities for runtime support
 */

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

#ifdef __ELF__
// Mark the object as not requiring an executable stack.
.section .note.GNU-stack,"",%progbits
#endif

#include "genesis/sbcl.h"
#include "lispregs.h"
#include "genesis/static-symbols.h"
#include "genesis/symbol.h"
#include "genesis/thread.h"

#define zero $0
#define AT $1
#define v0 $2
#define v1 $3
#define a0 $4
#define a1 $5
#define a2 $6
#define a3 $7
#define t0 $8
#define t1 $9
#define t2 $10
#define t3 $11
#define t4 $12
#define t5 $13
#define t6 $14
#define t7 $15
#define s0 $16
#define s1 $17
#define s2 $18
#define s3 $19
#define s4 $20
#define s5 $21
#define s6 $22
#define s7 $23
#define t8 $24
#define t9 $25
#define k0 $26
#define k1 $27
//#define gp $28
#define sp $29
#define s8 $30
#define ra $31

/*
 * LEAF - declare leaf routine
 */
#define	LEAF(symbol)                                    \
		.globl	symbol;                         \
		.align	2;                              \
		.type	symbol,@function;               \
		.ent	symbol,0;                       \
symbol:		.frame	sp,0,ra

/*
 * NESTED - declare nested routine entry point
 */
#define	NESTED(symbol, framesize, rpc)                  \
		.globl	symbol;                         \
		.align	2;                              \
		.type	symbol,@function;               \
		.ent	symbol,0;                       \
symbol:		.frame	sp, framesize, rpc

/*
 * END - mark end of function
 */
#define	END(function)                                   \
		.end	function;		        \
		.size	function,.-function

/*
 * EXPORT - export definition of symbol
 */
#define EXPORT(symbol)					\
		.globl	symbol;                         \
symbol:

/*
 * FEXPORT - export definition of a function symbol
 */
#define FEXPORT(symbol)					\
		.globl	symbol;				\
		.type	symbol,@function;		\
symbol:

/* zero (or anything non-nil) -> atomic=true and NIL -> atomic=false  */
#define BEGIN_PSEUDO_ATOMIC \
	.set	noreorder ; \
	sw 	zero, (PSEUDO_ATOMIC_ATOMIC+SYMBOL_VALUE_OFFSET-NIL)(reg_NIL) ; \
	.set	reorder
#define END_PSEUDO_ATOMIC(temp) \
	.set	noreorder ; \
	sw	reg_NIL, (PSEUDO_ATOMIC_ATOMIC+SYMBOL_VALUE_OFFSET-NIL)(reg_NIL) ; \
	lw	temp, (PSEUDO_ATOMIC_INTERRUPTED+SYMBOL_VALUE_OFFSET-NIL)(reg_NIL) ; \
	tne	zero, temp, 0 ; \
	.set	reorder

	.text

/*
 * Transfering control from Lisp into C
 */
 	NESTED(call_into_c, 0, ra)

	/* Setup the lisp stack. */
	move	reg_OCFP, reg_CFP
	move	reg_CFP, reg_CSP
	addu	reg_CSP, reg_CFP, 32

	/* C preserves this register. */
	lw	reg_L0, all_threads

	/* Mark us as in C land. */
	sw	reg_CSP, THREAD_FFCALL_ACTIVE_P_OFFSET(reg_L0)

	BEGIN_PSEUDO_ATOMIC

        sw      reg_OCFP, (reg_CFP)
	sw	reg_LIP, 4(reg_CFP)
	sw	reg_CODE, 8(reg_CFP)
	sw	$gp, 12(reg_CFP) // should this be saved? on the control stack?

	/* Save LISP state. */
	sw	reg_BSP, THREAD_BINDING_STACK_POINTER_OFFSET(reg_L0)
	sw	reg_CSP, THREAD_CONTROL_STACK_POINTER_OFFSET(reg_L0)
	sw	reg_CFP, THREAD_CONTROL_FRAME_POINTER_OFFSET(reg_L0)

	/* from the ABI: "When calling position independent functions
	   $25 must cotain the address of the called function." */
	move	$25, reg_CFUNC

	END_PSEUDO_ATOMIC(reg_NL4)

	/* Into C land we go. */
	jalr	$25

	lw	$gp, 12(reg_CFP)

	/* Pass 64bit return value to lisp land. */
	move	reg_NL0, v0		# reg_CFUNC
	move	reg_NL1, v1		# reg_NL4

	/*
	 * Clear boxed descriptor registers before allowing an interrupt.
	 * We can't rely on C saving some of those registers, they might
	 * have been GCed in the meanwhile.
	 */
	li	reg_A0, 0		# t0
	li	reg_A1, 0		# t1
	li	reg_A2, 0		# t2
	li	reg_A3, 0		# t3
	li	reg_A4, 0		# t4
	li	reg_A5, 0		# t5
	li	reg_FDEFN, 0		# t6
	li	reg_LEXENV, 0		# t7
	/*
	 * reg_NFP and reg_OCFP are pointing to fixed locations and are
	 * preserved by C.
	 */
	li	reg_LRA, 0		# s2
	li	reg_L1, 0		# t8
	li	reg_CODE, 0		# s8
	li	reg_LIP, 0		# ra

	BEGIN_PSEUDO_ATOMIC

	lw	reg_BSP, THREAD_BINDING_STACK_POINTER_OFFSET(reg_L0)

	lw	reg_LIP, 4(reg_CFP)
	lw	reg_CODE, 8(reg_CFP)

	END_PSEUDO_ATOMIC(reg_NL4)


	/* Reset the lisp stack. */
	/* Note: OCFP and CFP are in saved regs. */
	move	reg_CSP, reg_CFP
	move	reg_CFP, reg_OCFP

	/* Mark us as in Lisp land. */
	sw	zero, THREAD_FFCALL_ACTIVE_P_OFFSET(reg_L0)
	lw	reg_CARDBASE, gc_card_mark


	/* Return to LISP. */
	jr	reg_LIP
	END(call_into_c)
