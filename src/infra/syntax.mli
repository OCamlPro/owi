(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

val ( let* ) :
     ('a, 'err) Stdlib.Result.t
  -> ('a -> ('b, 'err) Stdlib.Result.t)
  -> ('b, 'err) Stdlib.Result.t

val ( let+ ) :
  ('a, 'err) Stdlib.Result.t -> ('a -> 'b) -> ('b, 'err) Stdlib.Result.t

val list_iter :
     ('a -> (unit, 'err) Stdlib.Result.t)
  -> 'a list
  -> (unit, 'err) Stdlib.Result.t

val list_map :
     ('a -> ('b, 'err) Stdlib.Result.t)
  -> 'a list
  -> ('b list, 'err) Stdlib.Result.t

val list_concat_map :
     ('a -> ('b list, 'err) Stdlib.Result.t)
  -> 'a list
  -> ('b list, 'err) Stdlib.Result.t

val list_fold_left :
     ('a -> 'b -> ('a, 'err) Stdlib.Result.t)
  -> 'a
  -> 'b list
  -> ('a, 'err) Stdlib.Result.t

val list_fold_left_map :
     ('a -> 'b -> ('a * 'c, 'err) Stdlib.Result.t)
  -> 'a
  -> 'b list
  -> ('a * 'c list, 'err) Stdlib.Result.t

val array_iter :
     ('a -> (unit, 'err) Stdlib.Result.t)
  -> 'a array
  -> (unit, 'err) Stdlib.Result.t

val array_iteri :
     (int -> 'a -> (unit, 'err) Stdlib.Result.t)
  -> 'a array
  -> (unit, 'err) Stdlib.Result.t

val dynarray_iter :
     ('a -> (unit, 'err) Stdlib.Result.t)
  -> 'a Dynarray.t
  -> (unit, 'err) Stdlib.Result.t

val dynarray_iteri :
     (int -> 'a -> (unit, 'err) Stdlib.Result.t)
  -> 'a Dynarray.t
  -> (unit, 'err) Stdlib.Result.t

val array_map :
     ('a -> ('b, 'err) Stdlib.Result.t)
  -> 'a array
  -> ('b array, 'err) Stdlib.Result.t

val array_mapi :
     (int -> 'a -> ('b, 'err) Stdlib.Result.t)
  -> 'a array
  -> ('b array, 'err) Stdlib.Result.t

val dynarray_map :
     ('a -> ('b, 'err) Stdlib.Result.t)
  -> 'a Dynarray.t
  -> ('b Dynarray.t, 'err) Stdlib.Result.t

val array_fold_left :
     ('a -> 'b -> ('a, 'err) Stdlib.Result.t)
  -> 'a
  -> 'b array
  -> ('a, 'err) Stdlib.Result.t

val array_fold_lefti :
     (int -> 'a -> 'b -> ('a, 'err) Stdlib.Result.t)
  -> 'a
  -> 'b array
  -> ('a, 'err) Stdlib.Result.t

val dynarray_fold_left :
     ('a -> 'b -> ('a, 'err) Stdlib.Result.t)
  -> 'a
  -> 'b Dynarray.t
  -> ('a, 'err) Stdlib.Result.t

val dynarray_fold_lefti :
     (int -> 'a -> 'b -> ('a, 'err) Stdlib.Result.t)
  -> 'a
  -> 'b Dynarray.t
  -> ('a, 'err) Stdlib.Result.t
