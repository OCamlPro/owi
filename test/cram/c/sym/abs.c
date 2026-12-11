#include <owi.h>
#include <stdio.h>
#include <stdlib.h>

int main(void) {
  int x = owi_int();
  owi_assume(x > -1000 && x < 1000);
  owi_assert(abs(x) >= 0 && abs(x) == abs(-x));
  owi_assert(labs((long)x) == abs(x));
  owi_assert(llabs((long long)x) == abs(x));
  owi_assert(fputc(x, stdout) == (unsigned char)x);
  return 0;
}
