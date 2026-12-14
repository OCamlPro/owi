(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

(** What [malloc(0)] returns in C programs, read by libc through the
    [owi.malloc_zero_is_null] import. *)

type t =
  | Unique  (** a unique pointer, as glibc *)
  | Null  (** NULL *)
  | Both  (** NULL or a unique pointer, both explored *)

(** The mode used by the running program, [Both] by default. *)
val mode : t ref

(** Boolean symbol for the [Both] mode, represents whether malloc(0) returns
    NULL on the current path. *)
val symbol : Smtml.Symbol.t
