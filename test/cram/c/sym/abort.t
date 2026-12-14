  $ owi c sym ./abort.c --no-value --no-stop-at-failure --deterministic-result-order
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32
  }
  
  owi: [ERROR] Reached problem!
  [13]
  $ owi c sym ./abort.c --no-value --no-stop-at-failure --deterministic-result-order --testcomp
  All OK!
