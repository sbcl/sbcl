#include "globals.h"
#include "lispregs.h"
#include "thread.h"
#include "genesis/thread.h"

#ifdef LISP_FEATURE_DARWIN
#define TYPE(name)
#define SIZE(name)
#define GNAME(var) _##var

#elif defined(LISP_FEATURE_WIN32)
#define TYPE(name)
#define SIZE(name)
#define GNAME(var) var
#else
#define TYPE(name) .type name,%function
#define SIZE(name) .size name,.-name
#define GNAME(var) var

#endif


#ifdef __ELF__
// Mark the object as not requiring an executable stack.
.section .note.GNU-stack,"",%progbits
#endif
