  $ owi c sym ./abort.c --no-stop-at-failure --deterministic-result-order
  owi: [ERROR] Assert failure: false
  model {
    symbol symbol_0 i32 1
  }
  
  owi: [ERROR] Assert failure: (i32.to_bool symbol_0)
  model {
    symbol symbol_0 i32 0
  }
  
  owi: [ERROR] Reached 2 problems!
  [13]
  $ owi c sym ./abort.c --no-stop-at-failure --deterministic-result-order --testcomp
  owi: [ERROR] Assert failure: (i32.to_bool symbol_0)
  model {
    symbol symbol_0 i32 0
  }
  
  owi: [ERROR] Reached problem!
  [13]
