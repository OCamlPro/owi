#include <owi.h>

/* The exploration never ends: the loop forks at each iteration. */
int main(void) {
  int n = owi_int();
  volatile int i = 0;
  while (i != n) {
    i++;
  }
  return 0;
}
