#ifndef _WIN32
#include <signal.h>

// Raise SIG after calling F, with other values in the registers where Lisp
// keeps its control stack pointers.
int raise_after_callback(int (*f)(void), int sig)
{
    int result = f();
#if defined __sparc__
    __asm__ volatile ("mov 1, %%g3; mov 1, %%g4" : : : "g3", "g4");
#elif defined __powerpc__ && !defined __powerpc64__
    __asm__ volatile ("li 15, 1; li 16, 1" : : : "15", "16");
#endif
    raise(sig);
    return result;
}
#endif

int unsigned_int_result_is_max(unsigned int (*f)(void))
{
    return f() == 0xffffffffu;
}

// Keep this last, so that reading at &return_uint - 4 probably does not
// go backwards off a page, for arch/os where KCFI is enabled in Lisp,
// but the CFLAGS did not specify -fsanitize=kcfi.
unsigned int return_uint(void) { return 0; } // for KCFI
