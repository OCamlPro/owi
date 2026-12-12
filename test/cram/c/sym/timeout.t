  $ owi c sym -w 1 --timeout-instr 3000 ./timeout.c
  owi: [ERROR] timeout
  [33]
  $ owi c sym -w 1 --timeout-instr 3000 --fail-on-assertion-only ./timeout.c
  owi: [ERROR] timeout
  [33]
  $ owi c sym -w 1 --timeout-instr 3000 --no-stop-at-failure ./timeout_bug.c
  owi: [ERROR] Assert failure: (bool.ne symbol_0 7)
  model {
    symbol symbol_0 i32 7
  }
  
  owi: [WARNING] timeout: the exploration is incomplete
  owi: [ERROR] Reached problem!
  [13]
