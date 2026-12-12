/* Linked with --malloc-zero=null: malloc(0) returns NULL. */
int __owi_malloc_zero_is_null(void) { return 1; }
