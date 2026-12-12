#include <owi.h>
#include <setjmp.h>

static jmp_buf env;

static void check(int x) {
  if (x > 10)
    longjmp(env, 1);
}

int main(void) {
  int x = owi_int();
  if (setjmp(env))
    return 1;
  check(x);
  return 0;
}
