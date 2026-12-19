int unsigned_int_result_is_max(unsigned int (*f)(void))
{
    return f() == 0xffffffffu;
}

// Keep this last, so that reading at &return_uint - 4 probably does not
// go backwards off a page, for arch/os where KCFI is enabled in Lisp,
// but the CFLAGS did not specify -fsanitize=kcfi.
unsigned int return_uint(void) { return 0; } // for KCFI
