When a worker crashes, don't say its "ALL OK!"
  $ (owi wasm sym -w 1 worker_crash.wat; echo "[$?]") 2>&1 | grep -E "^(owi:|\[[0-9]+\])"
  owi: [ERROR] a worker ended with exception File "src/symbolic/symbolic_wasm_ffi.ml", line 250, characters 22-28: Assertion failed, backtrace is: 
  owi: [ERROR] a worker crashed: the exploration is incomplete and no bug was found
  [105]

When a worker crashes but a bug is found, report that a bug is found and warn
that a worker crashed
  $ (owi wasm sym -w 1 --no-stop-at-failure --exploration=lifo worker_crash.wat; echo "[$?]") 2>&1 | grep -E "^(owi:|\[[0-9]+\])"
  owi: [ERROR] Trap: unreachable
  owi: [ERROR] a worker ended with exception File "src/symbolic/symbolic_wasm_ffi.ml", line 250, characters 22-28: Assertion failed, backtrace is: 
  owi: [WARNING] a worker crashed: the exploration is incomplete
  owi: [ERROR] Reached problem!
  [13]



