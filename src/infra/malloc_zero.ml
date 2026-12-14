(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

type t =
  | Unique
  | Null
  | Both

let mode = Atomic.make Both

(* Must match the MALLOC_ZERO_* values of libc's stdlib.c. *)
let to_int32 = function Unique -> 0l | Null -> 1l | Both -> 2l
