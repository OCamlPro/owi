(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

open Syntax

(* TODO: add entry_point *)
let cmd ~source_file ~timeout ~timeout_instr ~unsafe =
  let name = None in
  let* env =
    Env.Concrete.link_extern_module
      ~env:(Env.Concrete.empty ~context:())
      ~name:"owi"
      (* For the owi functions that the C libc calls by itself. *)
      (Cmd_wasm_replay.extern_module ~replay:false ([||], None))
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
