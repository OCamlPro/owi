#include <setjmp.h>

int setjmp(jmp_buf env) { return 0; }

_Noreturn void longjmp(jmp_buf env, int val) { __builtin_trap(); }
