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
    symbol symbol_0 i32 1 __owi_malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=f2 -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 0 __owi_malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=g1 -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 1 __owi_malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=g2 -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 0 __owi_malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./malloc_zero.c --entry-point=h -w1 -O0
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 0 __owi_malloc_zero_is_null
  }
  owi: [ERROR] Reached problem!
  [13]
On a given path, every malloc(0) returns the same kind of value:
  $ owi c sym ./malloc_zero.c --entry-point=k -w1 -O0
  All OK!
The model can be replayed:
  $ owi c sym ./malloc_zero.c --entry-point=f1 -w1 -O0 -o f1.wasm --model-out-file=model.scfg
  owi: [ERROR] Assert failure: false
  owi: [ERROR] Reached problem!
  [13]
  $ owi wasm replay --replay-file=model.scfg f1.wasm --entry-point=f1
  Assertion failure was correctly reached!
In a concrete run, only unique and null are allowed:
  $ owi c run ./malloc_zero.c --entry-point=f1 -O0 --malloc-zero=both
  Usage: owi c run [--help] [OPTION]… FILE…
  owi: option '--malloc-zero': invalid value 'both', expected either 'unique'
       or 'null'
  [124]
The fuzzer tries both:
  $ owi c fuzz ./malloc_zero.c --entry-point=f1 -O0 --seed=1 --rounds=50
  Found a bug with model: i32.const -118490910
  owi: [ERROR] Reached problem!
  [13]
  $ owi c fuzz ./malloc_zero.c --entry-point=f2 -O0 --seed=1 --rounds=50
  Found a bug with model: i32.const 0
  owi: [ERROR] Reached problem!
  [13]
wasm run takes the mode too, without both:
  $ owi wasm run malloc_zero.c --malloc-zero=both
  Usage: owi wasm run [--help] [OPTION]… FILE
  owi: option '--malloc-zero': invalid value 'both', expected either 'unique'
       or 'null'
  [124]
