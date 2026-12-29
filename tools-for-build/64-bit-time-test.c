#include <time.h>

int main ()
{
    if (sizeof(time_t) == 8 && sizeof(long) == 4)
        return 104;
    return 1;
}
