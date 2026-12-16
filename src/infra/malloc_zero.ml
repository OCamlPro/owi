(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

type t =
  | Unique
  | Null
  | Both

let mode = ref Both

let to_int32 = function Null -> 0l | Unique -> 1l | Both -> 2l
