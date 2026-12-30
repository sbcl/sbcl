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

// More arguments than there are registers, with 64-bit integers in odd places.
#define MIXED_ARGS(ARG) \
    ARG(int, a, -1) ARG(double, b, 2.5) ARG(long long, c, -3000000000003LL) \
    ARG(float, d, 4.5f) ARG(int, e, 5) ARG(int, f, -6) ARG(long long, g, 7000000000007LL) \
    ARG(double, h, 8.5) ARG(double, i, 9.5) ARG(int, j, -10) ARG(double, k, 11.5) \
    ARG(double, l, 12.5) ARG(double, m, 13.5) ARG(long long, n, 14000000000014LL) \
    ARG(double, o, 15.5) ARG(double, p, 16.5) ARG(double, q, 17.5) ARG(int, r, 18) \
    ARG(double, s, 19.5) ARG(double, t, 20.5) ARG(double, u, 21.5) ARG(int, v, -22) \
    ARG(long long, w, -23000000000023LL) ARG(double, x, 24.5) ARG(int, y, 25)

#define DECLARE(type, name, value) , type name
#define VALUE(type, name, value) , value
#define CHECK(type, name, value) if (name != value) wrong |= 1 << (#name[0] - 'a');

int wrong_mixed_args(int first MIXED_ARGS(DECLARE))
{
    int wrong = first != 1000;
    MIXED_ARGS(CHECK)
    return wrong;
}

int call_with_mixed_args(int (*f)(int first MIXED_ARGS(DECLARE)))
{
    return f(1000 MIXED_ARGS(VALUE));
}

// RISC-V and LoongArch pass it sign-extended, but only optimized code
// relies on that.
#if defined(__GNUC__) && !defined(__clang__)
__attribute__((optimize("O2")))
#endif
int unsigned_int_is_max(unsigned int x) { return x == 0xffffffffu; }

// Count the values that change during a call to F. Only optimized code keeps
// them in registers.
#if defined(__GNUC__) && !defined(__clang__)
__attribute__((optimize("O2")))
#endif
int values_changed_by_callback(unsigned int (*f)(void))
{
    volatile double doubles[12];
    volatile long longs[12];
    int i, changed = 0;
    for (i = 0; i < 12; i++) { doubles[i] = i + 0.5; longs[i] = i + 100; }
#define EACH(X) X(0) X(1) X(2) X(3) X(4) X(5) X(6) X(7) X(8) X(9) X(10) X(11)
#define LOAD(n) double d##n = doubles[n]; long l##n = longs[n];
#define COMPARE(n) changed += (d##n != doubles[n]) + (l##n != longs[n]);
    EACH(LOAD)
    f();
    EACH(COMPARE)
    return changed;
}

// The integers need all the integer argument registers on ARM.
int wrong_double_and_ints(double a, int b, int c, int d, int e)
{
    return a != 1.5 || b != 2 || c != 3 || d != 4 || e != 5;
}

// Keep these last, so that reading at &return_* - 4 probably does not
// go backwards off a page, for arch/os where KCFI is enabled in Lisp,
// but the CFLAGS did not specify -fsanitize=kcfi.
unsigned int return_uint(void) { return 0; } // for KCFI
int return_int(void) { return 0; } // for KCFI
