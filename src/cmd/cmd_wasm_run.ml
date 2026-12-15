(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

open Syntax

(* The owi imports the C libc makes by itself (not through owi.h), so that a
   compiled C program can run concretely. *)
let owi_extern_module =
  let open Concrete_extern.Func in
  let open Concrete_extern.Func.Syntax in
  let assert' n =
    if Prelude.Int32.equal 0l n then Concrete_choice.trap `Assert_failure
    else Concrete_choice.return ()
  in
  let malloc_zero_is_null () =
    (* A concrete run can not explore both: take glibc's behaviour. *)
    match !Malloc_zero.mode with
    | Unique | Both -> Concrete_choice.return 0l
    | Null -> Concrete_choice.return 1l
  in
  let print_char c =
    Log.app (fun m -> m "%c" (char_of_int (Int32.to_int c)));
    Concrete_choice.return ()
  in
  let prune () =
    Log.err (fun m -> m "Unexpected prune call.");
    exit 121
  in
  let exit (n : Concrete_value.i32) = exit (Int32.to_int n) in
  [ ("assert", Extern_func (i32 ^->. unit, assert'))
  ; ("malloc_zero_is_null", Extern_func (unit ^->. i32, malloc_zero_is_null))
  ; ("print_char", Extern_func (i32 ^->. unit, print_char))
  ; ("prune", Extern_func (unit ^->. unit, prune))
  ; ("exit", Extern_func (i32 ^->. unit, exit))
  ]

(* TODO: add entry_point *)
let cmd ~source_file ~timeout ~timeout_instr ~unsafe =
  let name = None in
  let* env =
    Env.Concrete.link_extern_module
      ~env:(Env.Concrete.empty ~context:())
      ~name:"owi" owi_extern_module
  in
  let* modul, env =
    Compile.Wasm.File.until_concrete_link env ~unsafe ~name source_file
  in
  let module Parameters = struct
    let timeout = timeout

    let timeout_instr = timeout_instr

    let use_ite_for_select = true

    let throw_away_trap = false

    let abstract_invariant = Abstract_invariant.empty ()
  end in
  let module I = Interpret.Concrete (Parameters) in
  let outcome, run_time =
    Benchmark.with_utime @@ fun () ->
    let to_run = I.modul ~env ~modul in
    let* _env =
      Concrete_choice.run_and_drop_state to_run Concrete_state.empty
    in
    Ok ()
  in
  Log.bench (fun m ->
    (* run_time shouldn't be none in bench mode *)
    let run_time = match run_time with None -> assert false | Some t -> t in
    m "Benchmarks:@\n@[<v>interpreter time: %fms@]" (run_time *. 1000.) );
  outcome
