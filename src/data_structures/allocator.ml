(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

include Map.Make (Int)

(* the linker allocates [next_key map + i] for the i-th item of a module,
including imports, but imports are not added to the map. So the [next_key]
function must return the largest key + 1, not [cardinal]. *)
let next_key map =
  match max_binding_opt map with None -> 0 | Some (key, _) -> key + 1

let add_manual k v map = add k v map

let add v map =
  let key = next_key map in
  let map = add key v map in
  (map, key)

let fold2 f (map1 : 'a t) (map2 : 'a t) acc =
  fold
    (fun k v1 ->
      let v2 =
        match find_opt k map2 with Some v2 -> v2 | None -> assert false
      in
      f k v1 v2 )
    map1 acc

let pp pp_v =
  Fmt.braces
    (Fmt.iter_bindings ~sep:Fmt.semi iter (fun ppf (k, v) ->
       Fmt.pf ppf "%d -> %a" k pp_v v ) )
