#include <owi.h>

/* A bug is found before the exploration times out. */
int main(void) {
  int n = owi_int();
  owi_assert(n != 7);
  volatile int i = 0;
  while (i != n)
    i++;
  return 0;
}
