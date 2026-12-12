(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

module C : sig
  type malloc_zero =
    | Unique  (** [malloc(0)] returns a unique pointer, as glibc. *)
    | Null  (** [malloc(0)] returns NULL. *)
    | Both  (** [malloc(0)] returns NULL or a unique pointer, both explored. *)

  val files_to_wasm_file :
       malloc_zero:malloc_zero
    -> testcomp:bool
    -> arch:int
    -> eacsl:bool
    -> entry_point:string option
    -> includes:Fpath.t list
    -> opt_lvl:string
    -> out_file:Fpath.t option
    -> property:Fpath.t option
    -> workspace:Fpath.t
    -> Fpath.t list
    -> Fpath.t Result.t
end

module Cpp : sig
  val files_to_wasm_file :
       entry_point:string option
    -> includes:Fpath.t list
    -> files:Fpath.t list
    -> opt_lvl:string
    -> out_file:Fpath.t option
    -> workspace:Fpath.t
    -> Fpath.t Result.t
end

module Go : sig
  val files_to_wasm_file :
       files:Fpath.t list
    -> out_file:Fpath.t option
    -> workspace:Fpath.t
    -> Fpath.t Result.t
end

module Haskell : sig
  val files_to_wasm_file :
       files:Fpath.t list
    -> out_file:Fpath.t option
    -> workspace:Fpath.t
    -> Fpath.t Result.t
end

module Llvm : sig
  val files_to_wasm_file :
       entry_point:string option
    -> files:Fpath.t list
    -> out_file:Fpath.t option
    -> workspace:Fpath.t
    -> Fpath.t Result.t
end

module Rust : sig
  val files_to_wasm_file :
       entry_point:string option
    -> files:Fpath.t list
    -> includes:'a
    -> opt_lvl:'b
    -> out_file:Fpath.t option
    -> Fpath.t Result.t
end

module Wasm : sig
  module File : sig
    val until_binary : unsafe:bool -> Fpath.t -> Binary.Module.t Result.t

    val until_validate : unsafe:bool -> Fpath.t -> Binary.Module.t Result.t

    (** compile a file with a given link state and produce a new link state and
        a runnable module *)
    val until_concrete_link :
         unsafe:bool
      -> name:string option
      -> Env.Concrete.t
      -> Fpath.t
      -> (Env.Concrete.modul * Env.Concrete.t) Result.t

    (** compile a file with a given link state and produce a new link state and
        a runnable module *)
    val until_symbolic_link :
         unsafe:bool
      -> name:string option
      -> Env.Symbolic.t
      -> Fpath.t
      -> (Env.Symbolic.modul * Env.Symbolic.t) Result.t

    (** compile a file with a given link state and produce a new link state and
        a runnable module *)
    val until_abstract_link :
         unsafe:bool
      -> name:string option
      -> Env.Abstract.t
      -> Fpath.t
      -> (Env.Abstract.modul * Env.Abstract.t) Result.t
  end

  module Text : sig
    val until_binary : unsafe:bool -> Text.Module.t -> Binary.Module.t Result.t

    val until_validate :
      unsafe:bool -> Text.Module.t -> Binary.Module.t Result.t

    (** compile a module with a given link state and produce a new link state
        and a runnable module *)
    val until_concrete_link :
         unsafe:bool
      -> name:string option
      -> Env.Concrete.t
      -> Text.Module.t
      -> (Env.Concrete.modul * Env.Concrete.t) Result.t

    (** compile a module with a given link state and produce a new link state
        and a runnable module *)
    val until_symbolic_link :
         unsafe:bool
      -> name:string option
      -> Env.Symbolic.t
      -> Text.Module.t
      -> (Env.Symbolic.modul * Env.Symbolic.t) Result.t

    (** compile a module with a given link state and produce a new link state
        and a runnable module *)
    val until_abstract_link :
         unsafe:bool
      -> name:string option
      -> Env.Abstract.t
      -> Text.Module.t
      -> (Env.Abstract.modul * Env.Abstract.t) Result.t
  end

  module Binary : sig
    val until_validate :
      unsafe:bool -> Binary.Module.t -> Binary.Module.t Result.t

    (** compile a module with a given link state and produce a new link state
        and a runnable module *)
    val until_concrete_link :
         unsafe:bool
      -> name:string option
      -> Env.Concrete.t
      -> Binary.Module.t
      -> (Env.Concrete.modul * Env.Concrete.t) Result.t

    (** compile a module with a given link state and produce a new link state
        and a runnable module *)
    val until_symbolic_link :
         unsafe:bool
      -> name:string option
      -> Env.Symbolic.t
      -> Binary.Module.t
      -> (Env.Symbolic.modul * Env.Symbolic.t) Result.t

    (** compile a module with a given link state and produce a new link state
        and a runnable module *)
    val until_abstract_link :
         unsafe:bool
      -> name:string option
      -> Env.Abstract.t
      -> Binary.Module.t
      -> (Env.Abstract.modul * Env.Abstract.t) Result.t
  end
end

module Zig : sig
  val files_to_wasm_file :
       entry_point:string option
    -> files:Fpath.t list
    -> includes:Fpath.t list
    -> out_file:Fpath.t option
    -> workspace:Fpath.t
    -> Fpath.t Result.t
end
