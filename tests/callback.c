int unsigned_int_result_is_max(unsigned int (*f)(void))
{
    return f() == 0xffffffffu;
}
