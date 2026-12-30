#if defined LISP_FEATURE_DARWIN
#if defined __ASSEMBLER__
#define REG(num) r##num
#define FREG(num) f##num
#else
#define REG(num) num
#define FREG(num) num
#endif
#else
#define REG(num) num
#define FREG(num) num
#endif

#define NREGS 32

#define reg_ZERO      REG(0)    /* Always 0 in lisp on 32-bit, a temp on 64-bit */
#define reg_NSP       REG(1)    /* The number/C stack pointer */
/* r2 belongs to the ABI: the TOC pointer on 64-bit */
#define reg_NL0       REG(3)    /* FF param/result 1 */
#define reg_NL1       REG(4)    /* FF param/result 2 */
#define reg_NL2       REG(5)    /* FF param 3 */
#define reg_NL3       REG(6)
#define reg_NL4       REG(7)
#define reg_NL5       REG(8)
#define reg_NL6       REG(9)    /* Last (7th) FF param */
#define reg_FDEFN     REG(10)   /* was NL7 until recently -dan */
#define reg_NARGS     REG(11)
/* The number stack frame pointer, which Lisp may save around FF-call,
 * and the address of the foreign function */
#ifdef LISP_FEATURE_64_BIT
#define reg_CFUNC     REG(12)
/* r13 is as if it does not exist */
#define reg_NFP       REG(20)
#elif defined LISP_FEATURE_DARWIN
#define reg_CFUNC     REG(12)
#define reg_NFP       REG(13)
#else
#define reg_NFP       REG(12)
#define reg_CFUNC     REG(13)
#endif
#define reg_BSP       REG(14)   /* Binding stack pointer */
#define reg_CFP       REG(15)   /* Control/value stack frame pointer */
#define reg_CSP       REG(16)   /* Control/value stack top */
#ifdef LISP_FEATURE_64_BIT
#define reg_CARDTABLE REG(17)   /* GC Card Table address */
#define reg_THREAD    REG(30)   /* TLS block pointer */
#else
#define reg_THREAD    REG(17)
#define reg_CNAME     REG(20)   /* Current function name */
#define reg_L2        REG(30)
#endif
#define reg_NULL      REG(18)   /* NIL and globals nearby */
#define reg_CODE      REG(19)   /* Current function object */
#define reg_LEXENV    REG(21)   /* And why burn a register for this ? */
#define reg_OCFP      REG(22)   /* The caller's reg_CFP */
#define reg_LRA       REG(23)   /* Lisp return address */
#define reg_A0        REG(24)   /* First function arg/return value */
#define reg_A1        REG(25)   /* Second. */
#define reg_A2        REG(26)   /*  */
#define reg_A3        REG(27)   /* Last of (only) 4 arg regs */
#define reg_L0        REG(28)   /* Tagged temp regs */
#define reg_L1        REG(29)
#define reg_LIP       REG(31)   /* Lisp Interior Pointer, e.g., locative */
