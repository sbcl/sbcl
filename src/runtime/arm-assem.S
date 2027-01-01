#include "lispregs.h"
#include "globals.h"
#include "genesis/sbcl.h"

#include "genesis/thread.h"

	.align
        .fpu vfp

#ifdef __ELF__
// Mark the object as not requiring an executable stack.
.section .note.GNU-stack,"",%progbits
#endif
