  $ owi wasm of_wat loop.wat
  $ owi wasm run loop.wasm -v
  owi: [INFO] typechecking ...
  owi: [INFO] linking      ...
  owi: [INFO] interpreting ...
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : call 19 (executed 0 times)
  owi: [INFO] calling func  : func anonymous
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : i32.const 3 (executed 0 times)
  owi: [INFO] stack         : [ i32.const 3 ]
  owi: [INFO] running instr : call 18 (executed 0 times)
  owi: [INFO] calling func  : func anonymous
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : i32.const 0 (executed 0 times)
  owi: [INFO] stack         : [ i32.const 0 ]
  owi: [INFO] running instr : local.set 1 (executed 0 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : loop (result i64) (executed 0 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : local.get 1 (executed 0 times)
  owi: [INFO] stack         : [ i32.const 0 ]
  owi: [INFO] running instr : i32.const 1 (executed 0 times)
  owi: [INFO] stack         : [ i32.const 1 ; i32.const 0 ]
  owi: [INFO] running instr : i32.add (executed 0 times)
  owi: [INFO] stack         : [ i32.const 1 ]
  owi: [INFO] running instr : local.tee 1 (executed 0 times)
  owi: [INFO] stack         : [ i32.const 1 ]
  owi: [INFO] running instr : local.get 0 (executed 0 times)
  owi: [INFO] stack         : [ i32.const 3 ; i32.const 1 ]
  owi: [INFO] running instr : i32.ne (executed 0 times)
  owi: [INFO] stack         : [ i32.const 1 ]
  owi: [INFO] running instr : if (executed 0 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : br 1 (executed 0 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : local.get 1 (executed 1 times)
  owi: [INFO] stack         : [ i32.const 1 ]
  owi: [INFO] running instr : i32.const 1 (executed 1 times)
  owi: [INFO] stack         : [ i32.const 1 ; i32.const 1 ]
  owi: [INFO] running instr : i32.add (executed 1 times)
  owi: [INFO] stack         : [ i32.const 2 ]
  owi: [INFO] running instr : local.tee 1 (executed 1 times)
  owi: [INFO] stack         : [ i32.const 2 ]
  owi: [INFO] running instr : local.get 0 (executed 1 times)
  owi: [INFO] stack         : [ i32.const 3 ; i32.const 2 ]
  owi: [INFO] running instr : i32.ne (executed 1 times)
  owi: [INFO] stack         : [ i32.const 1 ]
  owi: [INFO] running instr : if (executed 1 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : br 1 (executed 1 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : local.get 1 (executed 2 times)
  owi: [INFO] stack         : [ i32.const 2 ]
  owi: [INFO] running instr : i32.const 1 (executed 2 times)
  owi: [INFO] stack         : [ i32.const 1 ; i32.const 2 ]
  owi: [INFO] running instr : i32.add (executed 2 times)
  owi: [INFO] stack         : [ i32.const 3 ]
  owi: [INFO] running instr : local.tee 1 (executed 2 times)
  owi: [INFO] stack         : [ i32.const 3 ]
  owi: [INFO] running instr : local.get 0 (executed 2 times)
  owi: [INFO] stack         : [ i32.const 3 ; i32.const 3 ]
  owi: [INFO] running instr : i32.ne (executed 2 times)
  owi: [INFO] stack         : [ i32.const 0 ]
  owi: [INFO] running instr : if (executed 2 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : nop (executed 0 times)
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : i64.const 42 (executed 0 times)
  owi: [INFO] stack         : [ i64.const 42 ]
  owi: [INFO] running instr : drop (executed 0 times)
  $ owi wasm to_wat loop.wasm
  (module
    (type (func (param i32) (result i64)))
    (type (func (result i64)))
    (type (func))
    (func (param i32) (result i64) (local i32)
      i32.const 0
      local.set 1
      (loop (result i64)
        local.get 1
        i32.const 1
        i32.add
        local.tee 1
        local.get 0
        i32.ne
        (if
          (then
            br 1
          )
          (else
            nop
          )
        )
        i64.const 42)
    )
    (func
      i32.const 3
      call 0
      drop
    )
    (start 1)
  )
