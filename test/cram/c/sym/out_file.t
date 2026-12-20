With -o FILE.wat, the module is written in text format:
  $ owi c run out_file.c -o out_file.wat
  $ cat out_file.wat | grep "module"
  (module
  $ owi wasm run out_file.wat
With -o FILE.wasm, it is written in binary format:
  $ owi c run out_file.c -o out_file.wasm
  $ owi wasm to_wat out_file.wasm | grep "module"
  (module
