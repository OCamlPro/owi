#include <owi.h>
#include <stdlib.h>

int main(void) {
  int x = owi_int();
  int *p = malloc(4 * sizeof(int));
  for (int i = 0; i < 4; i++)
    p[i] = x + i;

  // Growing keeps the old contents.
  p = realloc(p, 1000 * sizeof(int));
  owi_assert(p != NULL);
  for (int i = 0; i < 4; i++)
    owi_assert(p[i] == x + i);

  // Shrinking keeps the beginning.
  p = realloc(p, 2 * sizeof(int));
  owi_assert(p[0] == x && p[1] == x + 1);

  // realloc(NULL, n) is malloc(n).
  char *q = realloc(NULL, 3);
  owi_assert(q != NULL);
  return 0;
}
