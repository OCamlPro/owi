With --malloc-zero=unique, malloc(0) returns a unique pointer, as glibc does:
  $ owi c sym ./malloc_zero.c --entry-point=f1 -w1 -O0 --malloc-zero=unique
  All OK!
  $ owi c sym ./malloc_zero.c --entry-point=f2 -w1 -O0 --malloc-zero=unique
  owi: [ERROR] Assert failure: false
  model
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=g1 -w1 -O0 --malloc-zero=unique
  All OK!
  $ owi c sym ./malloc_zero.c --entry-point=g2 -w1 -O0 --malloc-zero=unique
  owi: [ERROR] Assert failure: false
  model
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=h -w1 -O0 --malloc-zero=unique
  owi: [ERROR] Assert failure: false
  model
  owi: [ERROR] Reached problem!
  [13]
With --malloc-zero=null, it returns NULL:
  $ owi c sym ./malloc_zero.c --entry-point=f1 -w1 -O0 --malloc-zero=null
  owi: [ERROR] Assert failure: false
  model
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=f2 -w1 -O0 --malloc-zero=null
  All OK!
  $ owi c sym ./malloc_zero.c --entry-point=g1 -w1 -O0 --malloc-zero=null
  owi: [ERROR] Assert failure: false
  model
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=g2 -w1 -O0 --malloc-zero=null
  All OK!
  $ owi c sym ./malloc_zero.c --entry-point=h -w1 -O0 --malloc-zero=null
  All OK!
By default (--malloc-zero=both), it returns NULL or a unique pointer, and both
are explored:
  $ owi c sym ./malloc_zero.c --entry-point=f1 -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 1 malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=f2 -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 0 malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=g1 -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 1 malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=g2 -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 0 malloc_zero_is_null
    symbol symbol_1 i32 0 malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=h -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 0 malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
