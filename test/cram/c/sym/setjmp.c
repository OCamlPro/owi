#include <owi.h>
#include <setjmp.h>

/* setjmp/longjmp, as Catala's runtime uses them to report errors. */

jmp_buf b;

void fail(int code) { longjmp(b, code); }

int depth(int n, int code) {
  if (n == 0) {
    fail(code);
  }
  return depth(n - 1, code) + 1;
}

/* longjmp from a callee, with a symbolic condition */
void simple(void) {
  int x = owi_int();
  int c = setjmp(b);
  if (c) {
    owi_assert(c == 3 && x > 10);
    return;
  }
  if (x > 10) {
    fail(3);
  }
  owi_assert(x <= 10);
}

/* longjmp across many frames, with a symbolic value */
void deep(void) {
  int code = owi_int();
  owi_assume(code > 0);
  volatile int reached = 0;
  int c = setjmp(b);
  if (c) {
    owi_assert(c == code && reached == 1);
    return;
  }
  reached = 1;
  depth(20, code);
  owi_assert(0);
}

/* longjmp(b, 0) makes setjmp return 1 */
void zero(void) {
  if (setjmp(b)) {
    return;
  }
  fail(0);
  owi_assert(0);
}

jmp_buf inner;

/* nested setjmp: the innermost one catches, then the outer one */
void nested(void) {
  volatile int steps = 0;
  if (setjmp(b)) {
    owi_assert(steps == 2);
    return;
  }
  if (setjmp(inner)) {
    steps++;
    fail(1);
  }
  steps++;
  longjmp(inner, 1);
}

/* many setjmp calls in one function */
void many(void) {
  volatile int n = 0;
  jmp_buf bufs[6];
  for (int i = 0; i < 6; i++) {
    if (setjmp(bufs[i])) {
      n++;
      continue;
    }
  }
  if (n < 6) {
    longjmp(bufs[n], 1);
  }
  owi_assert(n == 6);
}

static jmp_buf env;

static void check(int x) {
  if (x > 10) {
    longjmp(env, 1);
  }
}

int main(void) {
  int x = owi_int();
  if (setjmp(env)) {
    return 1;
  }
  check(x);
  return 0;
}

/* a longjmp that reaches no setjmp is a bug */
void uncaught(void) {
  int x = owi_int();
  if (x == 42) {
    fail(1);
  }
}
