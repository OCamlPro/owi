(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

(** The owi module of a concrete execution. Symbols take their values from the
    model. When [replay] is true, a failed assertion means the bug was
    reproduced and is not an error. *)
val extern_module :
     replay:bool
  -> Concrete_value.t array * Smtml.Value.t option
  -> Concrete_extern.Module.t

val cmd :
     unsafe:bool
  -> replay_file:Fpath.t
  -> source_file:Fpath.t
  -> entry_point:string option
  -> invoke_with_symbols:bool
  -> unit Result.t
