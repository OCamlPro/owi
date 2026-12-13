#include <owi.h>
#include <stdint.h>
#include <stdlib.h>

int main(void) {
  /* 65536 * 65537 does not fit in a size_t: calloc must return NULL */
  owi_assert(calloc(65536, 65537) == NULL);
  owi_assert(calloc(SIZE_MAX, 2) == NULL);

  int *p = calloc(100, sizeof(int));
  owi_assert(p != NULL);
  for (int i = 0; i < 100; i++)
    owi_assert(p[i] == 0);
  return 0;
}
