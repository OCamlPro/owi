#include <setjmp.h>

/* Runtime called by clang's -wasm-enable-sjlj lowering: longjmp throws a Wasm
   exception, caught by the function that called setjmp. */

struct jmp_buf_impl {
  void *func_invocation_id; /* invocation of the caller of setjmp */
  unsigned int label;
  struct arg { /* thrown by longjmp */
    void *env;
    int val;
  } arg;
};

_Static_assert(sizeof(struct jmp_buf_impl) <= sizeof(jmp_buf),
               "jmp_buf is too small");

/* Since clang 22, the runtime must define the tag thrown by longjmp.
   TODO: remove this conditional once clang 22 or later is available on the
   platforms we support. */
#if __clang_major__ >= 22
__asm__(".globl __c_longjmp\n.tagtype __c_longjmp i32\n__c_longjmp:\n");
#endif

void __wasm_setjmp(void *env, unsigned int label, void *func_invocation_id) {
  struct jmp_buf_impl *jb = env;
  if (label == 0 || func_invocation_id == 0) {
    __builtin_trap();
  }
  jb->func_invocation_id = func_invocation_id;
  jb->label = label;
}

unsigned int __wasm_setjmp_test(void *env, void *func_invocation_id) {
  struct jmp_buf_impl *jb = env;
  if (jb->label == 0 || func_invocation_id == 0) {
    __builtin_trap();
  }
  if (jb->func_invocation_id == func_invocation_id) {
    return jb->label;
  }
  return 0;
}

_Noreturn void __wasm_longjmp(void *env, int val) {
  struct jmp_buf_impl *jb = env;
  jb->arg.env = env;
  jb->arg.val = val == 0 ? 1 : val;
  __builtin_wasm_throw(1, &jb->arg); /* tag 1 is __c_longjmp */
}

/* Only reached by calls clang did not lower, e.g. through a function pointer. */

int setjmp(jmp_buf env) { return 0; }

_Noreturn void longjmp(jmp_buf env, int val) { __wasm_longjmp(env, val); }
