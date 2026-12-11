#ifndef _SETJMP_H_
#define _SETJMP_H_

struct __jmp_buf_tag {};

typedef struct __jmp_buf_tag jmp_buf[1];

int setjmp(jmp_buf);

/* Not supported: setjmp saves no context, so longjmp traps. */
_Noreturn void longjmp(jmp_buf, int);

#endif
