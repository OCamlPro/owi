(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

open Syntax

let abs ~arch ~malloc_zero ~debug_trace ~eacsl ~entry_point ~files ~includes
  ~opt_lvl ~out_file ~property ~unsafe ~workspace =
  Atomic.set Malloc_zero.mode malloc_zero;
  let* source_file =
    (* TODO: I guess property is not needed in abstract mode, it could be removed ? *)
    Compile.C.files_to_wasm_file ~testcomp:false ~arch ~eacsl ~entry_point
      ~includes ~opt_lvl ~out_file ~property ~workspace files
  in
  Cmd_wasm_abs.cmd ~debug_trace ~entry_point ~source_file ~unsafe

let fuzz ~arch ~malloc_zero ~eacsl ~entry_point ~files ~includes ~opt_lvl
  ~out_file ~property ~rounds ~seed ~testcomp ~timeout ~timeout_instr ~unsafe
  ~workspace =
  Atomic.set Malloc_zero.mode malloc_zero;
  let* source_file =
    Compile.C.files_to_wasm_file ~testcomp ~arch ~eacsl ~entry_point ~includes
      ~opt_lvl ~out_file ~property ~workspace files
  in
  Cmd_wasm_fuzz.cmd ~entry_point ~rounds ~seed ~source_file ~timeout
    ~timeout_instr ~unsafe

let hunt ~arch ~malloc_zero ~eacsl ~entry_point ~files ~includes ~opt_lvl
  ~out_file ~property ~rounds ~seed
  ~(symbolic_parameters : Symbolic_parameters.t) ~testcomp ~workspace =
  Atomic.set Malloc_zero.mode malloc_zero;
  let* source_file =
    Compile.C.files_to_wasm_file ~testcomp ~arch ~eacsl ~entry_point ~includes
      ~opt_lvl ~out_file ~property ~workspace files
  in
  (* TODO: move these 3 out of symbolic param and put them in a dedicated monadic_interpreter_parameters ? *)
  let { Symbolic_parameters.timeout; timeout_instr; unsafe; _ } =
    symbolic_parameters
  in
  Cmd_wasm_hunt.cmd ~entry_point ~rounds ~seed ~source_file ~symbolic_parameters
    ~timeout ~timeout_instr ~unsafe ~workspace

let run ~arch ~malloc_zero ~eacsl ~entry_point ~files ~includes ~opt_lvl
  ~out_file ~property ~timeout ~timeout_instr ~unsafe ~workspace =
  Atomic.set Malloc_zero.mode malloc_zero;
  let* source_file =
    (* TODO: I guess property is not needed in concrete run mode, it could be removed ? *)
    Compile.C.files_to_wasm_file ~testcomp:false ~arch ~eacsl ~entry_point
      ~includes ~opt_lvl ~out_file ~property ~workspace files
  in
  Cmd_wasm_run.cmd ~source_file ~timeout ~timeout_instr ~unsafe

let sym ~arch ~malloc_zero ~eacsl ~entry_point ~files ~includes ~opt_lvl
  ~out_file ~property ~symbolic_parameters ~testcomp ~workspace =
  Atomic.set Malloc_zero.mode malloc_zero;
  let* source_file =
    Compile.C.files_to_wasm_file ~testcomp ~arch ~eacsl ~entry_point ~includes
      ~opt_lvl ~out_file ~property ~workspace files
  in
  Cmd_wasm_sym.cmd ~entry_point ~source_file ~symbolic_parameters ~workspace
