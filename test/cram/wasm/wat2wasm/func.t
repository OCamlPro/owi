  $ owi wasm of_wat func.wat
  $ owi wasm run func.wasm -v
  owi: [INFO] typechecking ...
  owi: [INFO] linking      ...
  owi: [INFO] interpreting ...
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : call 19 (executed 0 times)
  owi: [INFO] calling func  : func anonymous
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : f32.const 40.400_001_525_878_906 (executed 0 times)
  owi: [INFO] stack         : [ f32.const 40.400_001_525_878_906 ]
  owi: [INFO] running instr : call 18 (executed 0 times)
  owi: [INFO] calling func  : func anonymous
  owi: [INFO] stack         : [  ]
  owi: [INFO] running instr : f32.const 2.019_999_980_926_513_7 (executed 0 times)
  owi: [INFO] stack         : [ f32.const 2.019_999_980_926_513_7 ]
  owi: [INFO] running instr : local.tee 1 (executed 0 times)
  owi: [INFO] stack         : [ f32.const 2.019_999_980_926_513_7 ]
  owi: [INFO] running instr : local.get 0 (executed 0 times)
  owi: [INFO] stack         : [ f32.const 40.400_001_525_878_906 ; f32.const 2.019_999_980_926_513_7 ]
  owi: [INFO] running instr : f32.add (executed 0 times)
  owi: [INFO] stack         : [ f32.const 42.420_001_983_642_578 ]
  owi: [INFO] running instr : drop (executed 0 times)
  $ owi wasm to_wat func.wasm
  (module
    (type (func (param f32) (result f32)))
    (type (func))
    (func (param f32) (result f32) (local f32)
      f32.const 2.019_999_980_926_513_7
      local.tee 1
      local.get 0
      f32.add
    )
    (func
      f32.const 40.400_001_525_878_906
      call 0
      drop
    )
    (start 1)
  )
