#include <setjmp.h>
#include <stddef.h>
#include <stdlib.h>

/* Opaque buffer large enough for any supported platform's jmp_buf. */
typedef struct
{
    unsigned char data[256];
} capy_jmp_buf;

typedef void (*capy_scheme_entry_fn)(void *data);

/*
 * Calls `entry(data)` under setjmp: 0 if it returns, 1 if cut short by longjmp.
 * Keeps setjmp's returns-twice behaviour in C, so Rust sees one return.
 */

int capy_with_setjmp(capy_jmp_buf *env, capy_scheme_entry_fn entry, void *data)
{
    if (_setjmp(*(jmp_buf *)env) == 0)
    {
        entry(data);
        return 0;
    }
    return 1;
}

void capy_longjmp(capy_jmp_buf *env, int val)
{
    _longjmp(*(jmp_buf *)env, val == 0 ? 1 : val);
}
