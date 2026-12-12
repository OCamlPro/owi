#include <owi.h>

/* Linked with --malloc-zero=both: malloc(0) returns NULL or a unique pointer,
   both are explored. */
int __owi_malloc_zero_is_null(void) {
  return owi_named_bool("malloc_zero_is_null");
}
