#ifndef _ARM64_ARCH_H
#define _ARM64_ARCH_H

#define ARCH_HAS_LINK_REGISTER

#ifdef LISP_FEATURE_UDF_BREAKPOINTS
/* UDF #imm16: 0000_0000_0000_0000 | imm16[15:0].
 * Trap codes start at trap_Halt (8), so zeroed memory (0x00000000) is rejected. */
#define ARM64_TRAP_P(inst) (((inst) >> 16) == 0 && ((inst) & 0xFF) >= trap_Halt)
#define ARM64_TRAP_CODE(inst) ((inst) & 0xFF)
#define ARM64_TRAP_FIRST_ARG(inst) (((inst) >> 8) & 0xFF)
#define ARM64_ENCODE_TRAP(code) ((uint32_t)(code))
#else
/* BRK #imm16: 1101_0100_001 | imm16[15:0] | 00000 (high 11 bits = 0x6A1). */
#define ARM64_TRAP_P(inst) (((inst) >> 21) == 0x6A1)
#define ARM64_TRAP_CODE(inst) (((inst) >> 5) & 0xFF)
#define ARM64_TRAP_FIRST_ARG(inst) (((inst) >> 13) & 0xFF)
#define ARM64_ENCODE_TRAP(code) ((0x6A1U << 21) | ((uint32_t)(code) << 5))
#endif

os_context_register_t *os_context_flags_addr(os_context_t *context);

#endif /* _ARM64_ARCH_H */
