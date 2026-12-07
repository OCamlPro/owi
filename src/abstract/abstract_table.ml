(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

type t = unit

let init ~null_heap_type:_ _ = ()

let size _ = assert false

let get_type _ = assert false

let pp ppf _ = Fmt.pf ppf ""

let copy ~t_src:_ ~t_dst:_ ~src:_ ~dst:_ = assert false

let grow _ = assert false

let fill _ = assert false

let set _ = assert false

let get _ = assert false

let typ _ = assert false

let max_size _ = assert false
