(module
  (import "owi" "i32_symbol" (func $i32_symbol (result i32)))

  (table $t (ref func)
    (elem $f1 $f2)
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

  (func $start
    i32.const 2 ;; param
    call $i32_symbol
    (if (result i32) (then i32.const 0) (else i32.const 1)) ;; tbl_i
    call_indirect (type $type)
    drop
  )

  (start $start)
)
