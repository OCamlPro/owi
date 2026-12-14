(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

type t =
  | Unique
  | Null
  | Both

let mode = ref Both

let symbol = Smtml.Symbol.make_const Ty_bool "malloc_zero_is_null"
