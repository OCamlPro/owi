When a worker crashes, don't say its "ALL OK!"
  $ OCAMLRUNPARAM=b=0 owi wasm sym -w 1 worker_crash.wat
  owi: [ERROR] a worker ended with exception File "src/symbolic/symbolic_wasm_ffi.ml", line 250, characters 22-28: Assertion failed, backtrace is: 
               use OCAMLRUNPARAM=b to get the backtrace
  owi: [ERROR] a worker crashed: the exploration is incomplete and no bug was found
  [105]

When a worker crashes but a bug is found, report that a bug is found and warn
that a worker crashed
  $ OCAMLRUNPARAM=b=0 owi wasm sym -w 1 --no-stop-at-failure --exploration=lifo worker_crash.wat
  owi: [ERROR] Trap: unreachable
  model {
    symbol symbol_0 i32 7
  }
  
  owi: [ERROR] a worker ended with exception File "src/symbolic/symbolic_wasm_ffi.ml", line 250, characters 22-28: Assertion failed, backtrace is: 
               use OCAMLRUNPARAM=b to get the backtrace
  owi: [WARNING] a worker crashed: the exploration is incomplete
  owi: [ERROR] Reached problem!
  [13]



