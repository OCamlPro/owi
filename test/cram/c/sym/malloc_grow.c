#include <stdlib.h>
#include <owi.h>

int main(void) {
  // Larger than the initial memory: writing to its last byte needs malloc to
  // grow the memory.
  unsigned int n = 64 * 1024 * 1024;
  char *p = malloc(n);
  owi_assert(p != NULL);
  p[n - 1] = 42;
  owi_assert(p[n - 1] == 42);
  // Too big for the 32-bit address space.
  owi_assert(malloc((size_t)-1) == NULL);
  return 0;
}
