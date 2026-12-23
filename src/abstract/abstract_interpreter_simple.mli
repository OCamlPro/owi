(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

type t =
  | State of Abstract_interpreter_state.t
  | Unreachable

val eval_instr :
  Abstract_interpreter_state.t -> uuid:int -> Binary.simple_instruction -> t
