  $ owi wasm abs non_rec.wat -v
  owi: [INFO] parsing      ...
  owi: [INFO] checking     ...
  owi: [INFO] typechecking ...
  owi: [INFO] linking      ...
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {3} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : drop

  $ owi wasm abs rec.wat -v
  owi: [INFO] parsing      ...
  owi: [INFO] checking     ...
  owi: [INFO] typechecking ...
  owi: [INFO] linking      ...
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 19
  owi: [INFO] calling func  : func incr
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ; i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [ERROR] Too many recursive calls

  $ owi wasm abs ref.wat -v
  owi: [INFO] parsing      ...
  owi: [INFO] checking     ...
  owi: [INFO] typechecking ...
  owi: [INFO] linking      ...
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : ref.func 19
  owi: internal error, uncaught exception:
       File "src/abstract/abstract_ref.ml", line 87, characters 2-8: Assertion failed
       Raised at Owi__Abstract_ref.func in file "src/abstract/abstract_ref.ml", line 87, characters 2-14
       Called from Owi__Abstract_interpreter_simple.eval_ref in file "src/abstract/abstract_interpreter_simple.ml", line 2012, characters 37-58
       Called from Owi__Abstract_interpreter_control_flow.DenotFixpoint.eval_instr.(fun) in file "src/abstract/abstract_interpreter_control_flow.ml", line 686, characters 18-58
       Called from Owi__Abstract_interpreter_control_flow.DenotFixpoint.eval_expr.loop in file "src/abstract/abstract_interpreter_control_flow.ml", line 265, characters 32-54
       Called from Owi__Abstract_interpreter_control_flow.DenotFixpoint.eval_func in file "src/abstract/abstract_interpreter_control_flow.ml", line 339, characters 27-55
       Called from Owi__Abstract_interpreter_control_flow.DenotFixpoint.eval_instr.(fun) in file "src/abstract/abstract_interpreter_control_flow.ml", line 487, characters 22-58
       Called from Owi__Abstract_interpreter_control_flow.DenotFixpoint.eval_expr.loop in file "src/abstract/abstract_interpreter_control_flow.ml", line 265, characters 32-54
       Called from Owi__Abstract_interpreter_control_flow.eval_exprs in file "src/abstract/abstract_interpreter_control_flow.ml", line 715, characters 8-68
       Called from Owi__Cmd_wasm_abs.cmd in file "src/cmd/cmd_wasm_abs.ml", line 24, characters 16-67
       Called from Stdlib__Result.map in file "result.ml", line 27, characters 32-37
       Called from Cmdliner_term.app.(fun) in file "cmdliner_term.ml", line 22, characters 19-24
       Called from Cmdliner_eval.run_parser in file "cmdliner_eval.ml", line 41, characters 7-16
  [125]

  $ owi wasm abs indirect.wat -v
  owi: [INFO] parsing      ...
  owi: [INFO] checking     ...
  owi: [INFO] typechecking ...
  owi: [INFO] linking      ...
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 0
  owi: [INFO] stack         : [ i32 {0} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 0
  owi: [INFO] stack         : [ i32 {0} ; i32 {0} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ; i32 {0} ; i32 {0} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : table.init 0 0
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : elem.drop 0
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 20
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 1
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 0
  owi: [INFO] stack         : [ i32 {0} ; i32 {1} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call_indirect 0  (param i32) (result i32)
  owi: [ERROR] Call indirect with a possibily out of bounds index of the table
  owi: [INFO] calling func  : func f
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {1} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.eqz
  owi: [INFO] stack         : [ i32 {0} ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : if
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : block
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {1}) ]
  owi: [INFO] running instr : i32.const 2
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : drop

  $ owi wasm abs indirect2.wat -v
  owi: [INFO] parsing      ...
  owi: [INFO] checking     ...
  owi: [INFO] typechecking ...
  owi: [INFO] linking      ...
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 0
  owi: [INFO] stack         : [ i32 {0} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 0
  owi: [INFO] stack         : [ i32 {0} ; i32 {0} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 8
  owi: [INFO] stack         : [ i32 {8} ; i32 {0} ; i32 {0} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : table.init 0 0
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : elem.drop 0
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 28
  owi: [INFO] calling func  : func start
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : i32.const 2
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call 0
  owi: [INFO] stack         : [ i32 [--..--] ; i32 {2} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : call_indirect 0  (param i32) (result i32)
  owi: [ERROR] Call indirect with a possibily out of bounds index of the table
  owi: [INFO] calling func  : func f1
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 10
  owi: [INFO] stack         : [ i32 {10} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] calling func  : func f2
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 20
  owi: [INFO] stack         : [ i32 {20} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] calling func  : func f3
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 30
  owi: [INFO] stack         : [ i32 {30} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] calling func  : func f4
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 40
  owi: [INFO] stack         : [ i32 {40} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] calling func  : func f5
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 50
  owi: [INFO] stack         : [ i32 {50} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] calling func  : func f6
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 60
  owi: [INFO] stack         : [ i32 {60} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] calling func  : func f7
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 70
  owi: [INFO] stack         : [ i32 {70} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] calling func  : func f8
  owi: [INFO] stack         : [  ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : local.get 0
  owi: [INFO] stack         : [ i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.const 80
  owi: [INFO] stack         : [ i32 {80} ; i32 {2} ]
  owi: [INFO] locals        : [ (0 -> i32 {2}) ]
  owi: [INFO] running instr : i32.add
  owi: [INFO] stack         : [ i32 {12; 22; 32; 42; 52; 62; 72; 82} ]
  owi: [INFO] locals        : [  ]
  owi: [INFO] running instr : drop
