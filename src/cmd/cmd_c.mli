(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

val abs :
     arch:int
  -> malloc_zero:Compile.C.malloc_zero
  -> debug_trace:string option
  -> eacsl:bool
  -> entry_point:string option
  -> files:Fpath.t list
  -> includes:Fpath.t list
  -> opt_lvl:string
  -> out_file:Fpath.t option
  -> property:Fpath.t option
  -> unsafe:bool
  -> workspace:Fpath.t
  -> unit Result.t

val fuzz :
     arch:int
  -> malloc_zero:Compile.C.malloc_zero
  -> eacsl:bool
  -> entry_point:string option
  -> files:Fpath.t list
  -> includes:Fpath.t list
  -> opt_lvl:string
  -> out_file:Fpath.t option
  -> property:Fpath.t option
  -> rounds:int option
  -> seed:int option
  -> testcomp:bool
  -> timeout:float option
  -> timeout_instr:int option
  -> unsafe:bool
  -> workspace:Fpath.t
  -> unit Result.t

val hunt :
     arch:int
  -> malloc_zero:Compile.C.malloc_zero
  -> eacsl:bool
  -> entry_point:string option
  -> files:Fpath.t list
  -> includes:Fpath.t list
  -> opt_lvl:string
  -> out_file:Fpath.t option
  -> property:Fpath.t option
  -> rounds:int option
  -> seed:int option
  -> symbolic_parameters:Symbolic_parameters.t
  -> testcomp:bool
  -> workspace:Fpath.t
  -> unit Result.t

val run :
     arch:int
  -> malloc_zero:Compile.C.malloc_zero
  -> eacsl:bool
  -> entry_point:string option
  -> files:Fpath.t list
  -> includes:Fpath.t list
  -> opt_lvl:string
  -> out_file:Fpath.t option
  -> property:Fpath.t option
  -> timeout:float option
  -> timeout_instr:int option
  -> unsafe:bool
  -> workspace:Fpath.t
  -> unit Result.t

val sym :
     arch:int
  -> malloc_zero:Compile.C.malloc_zero
  -> eacsl:bool
  -> entry_point:string option
  -> files:Fpath.t list
  -> includes:Fpath.t list
  -> opt_lvl:string
  -> out_file:Fpath.t option
  -> property:Fpath.t option
  -> symbolic_parameters:Symbolic_parameters.t
  -> testcomp:bool
  -> workspace:Fpath.t
  -> unit Result.t
