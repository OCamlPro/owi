(module
  (import "owi" "i32_symbol" (func $i32_symbol (result i32)))

  (table $t (ref func)
    (elem $f1 $f2 $f3 $f4 $f5 $f6 $f7 $f8)
  )

  (type $type (func (param i32) (result i32)))

  (func $f1 (param $x i32) (result i32)
    local.get $x
    i32.const 10
    i32.add
  )

  (func $f2 (param $x i32) (result i32)
    local.get $x
    i32.const 20
    i32.add
  )

  (func $f3 (param $x i32) (result i32)
    local.get $x
    i32.const 30
    i32.add
  )

  (func $f4 (param $x i32) (result i32)
    local.get $x
    i32.const 40
    i32.add
  )

  (func $f5 (param $x i32) (result i32)
    local.get $x
    i32.const 50
    i32.add
  )

  (func $f6 (param $x i32) (result i32)
    local.get $x
    i32.const 60
    i32.add
  )

  (func $f7 (param $x i32) (result i32)
    local.get $x
    i32.const 70
    i32.add
  )

  (func $f8 (param $x i32) (result i32)
    local.get $x
    i32.const 80
    i32.add
  )

  (func $start
    i32.const 2 ;; param
    call $i32_symbol
    call_indirect (type $type)
    drop
  )

  (start $start)
)
