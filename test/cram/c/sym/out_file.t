With -o FILE.wat, the module is written in text format:
  $ owi c run out_file.c -o out_file.wat
  $ cat out_file.wat
  (module
    (type (func (result i32)))
    (type (func (param i32) (param i32) (result i32)))
    (global (mut i32) i32.const 8389632)
    (memory 129)
    (func (result i32)
      i32.const 0
    )
    (func (param i32) (param i32) (result i32)
      call 0
    )
    (export "memory" (memory 0))
    (export "main" (func 1))
  )
  $ owi wasm run out_file.wat
With -o FILE.wasm, it is written in binary format:
  $ owi c run out_file.c -o out_file.wasm
  $ owi wasm to_wat out_file.wasm
  (module
    (type (func (result i32)))
    (type (func (param i32) (param i32) (result i32)))
    (global (mut i32) i32.const 8389632)
    (memory 129)
    (func (result i32)
      i32.const 0
    )
    (func (param i32) (param i32) (result i32)
      call 0
    )
    (export "memory" (memory 0))
    (export "main" (func 1))
  )
