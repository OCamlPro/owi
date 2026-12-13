#ifndef _SETJMP_H_
#define _SETJMP_H_

/* Same size as in wasi-libc. */
struct __jmp_buf_tag {
  unsigned long long __jb[8];
};

typedef struct __jmp_buf_tag jmp_buf[1];

/* Lowered by clang to the runtime of src/setjmp.c. */
int setjmp(jmp_buf);

_Noreturn void longjmp(jmp_buf, int);

#endif
