(module
  (import "owi" "i32_symbol" (func $i32_symbol (result i32)))
  (import "wasi_snapshot_preview1" "fd_read"
    (func $fd_read (param i32 i32 i32 i32) (result i32)))
  (memory 1)
  (func $main
    (local $x i32)
    (local.set $x (call $i32_symbol))
    (if (i32.eq (local.get $x) (i32.const 5)) (then (drop (call $fd_read (i32.const 0) (i32.const 0) (i32.const 0) (i32.const 0)))))
    (if (i32.eq (local.get $x) (i32.const 7)) (then unreachable)))
  (start $main))
