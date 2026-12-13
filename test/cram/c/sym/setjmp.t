longjmp goes back to the matching setjmp, through any number of frames:
  $ owi c sym ./setjmp.c --no-value
  All OK!
  $ owi c sym ./setjmp.c --entry-point=simple -w1 -O0
  All OK!
  $ owi c sym ./setjmp.c --entry-point=deep -w1 -O0
  All OK!
  $ owi c sym ./setjmp.c --entry-point=zero -w1 -O0
  All OK!
  $ owi c sym ./setjmp.c --entry-point=nested -w1 -O0
  All OK!
  $ owi c sym ./setjmp.c --entry-point=many -w1 -O0
  All OK!
A longjmp that reaches no setjmp is reported:
  $ owi c sym ./setjmp.c --entry-point=uncaught -w1 -O0
  owi: [ERROR] Trap: uncaught exception
  model {
    symbol symbol_0 i32 42
  }
  owi: [ERROR] Reached problem!
  [13]
