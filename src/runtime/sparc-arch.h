#ifndef _SPARC_ARCH_H
#define _SPARC_ARCH_H

#define ARCH_HAS_NPC_REGISTER

extern void sparc_flush_icache(os_vm_address_t address, os_vm_size_t length);

#endif /* _SPARC_ARCH_H */
