(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

(** What [malloc(0)] returns in C programs: C allows NULL or a unique pointer.
    The libc reads it through the [owi.malloc_zero_mode] import. *)

type t =
  | Unique  (** a unique pointer, as glibc *)
  | Null  (** NULL *)
  | Both  (** NULL or a unique pointer, both explored *)

(** The mode used by the running program, [Both] by default. *)
val mode : t Atomic.t

(** The value returned by [owi.malloc_zero_mode]. *)
val to_int32 : t -> int32
