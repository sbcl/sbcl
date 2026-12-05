#ifndef _ARM64_ARCH_H
#define _ARM64_ARCH_H

#define ARCH_HAS_LINK_REGISTER

/* BRK #imm16: 1101_0100_001 | imm16[15:0] | 00000 (high 11 bits = 0x6A1). */
#define ARM64_TRAP_P(inst) (((inst) >> 21) == 0x6A1)
#define ARM64_TRAP_CODE(inst) (((inst) >> 5) & 0xFF)
#define ARM64_TRAP_FIRST_ARG(inst) (((inst) >> 13) & 0xFF)
#define ARM64_ENCODE_TRAP(code) ((0x6A1U << 21) | ((uint32_t)(code) << 5))

os_context_register_t *os_context_flags_addr(os_context_t *context);

#endif /* _ARM64_ARCH_H */
