(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

open Binary
open Module
open Syntax
open Fmt

type typ =
  | Num_type of Text.num_type
  | Ref_type of ref_type
  | Bot_ref
  | Any
  | Something

let sp fmt () = Fmt.string fmt " "

let pp_typ fmt = function
  | Num_type t -> Text.pp_num_type fmt t
  | Ref_type t -> pp_ref_type fmt t
  | Bot_ref -> string fmt "(ref bot)"
  | Any -> string fmt "any"
  | Something -> string fmt "something"

let pp_typ_list fmt l = list ~sep:sp pp_typ fmt l

let typ_of_val_type = function
  | Binary.Ref_type rt -> Ref_type rt
  | Num_type t -> Num_type t

let typ_of_pt pt = typ_of_val_type @@ snd pt

module Index = struct
  module M = Int
  module Map = Map.Make (Int)
  include M
end

let check_mem modul n =
  if n >= Array.length modul.mem then Error (`Unknown_memory (Text.Raw n))
  else
    match modul.mem.(n) with
    | Local (_, I64 _) | Imported { typ = I64 _; _ } -> Ok true
    | Local (_, I32 _) | Imported { typ = I32 _; _ } -> Ok false

let check_data modul n =
  if n >= Array.length modul.data then Error (`Unknown_data (Text.Raw n))
  else Ok ()

let check_heap_type (modul : Module.t) = function
  | TypeUse i when i >= Array.length modul.types ->
    Error (`Unknown_type (Text.Raw i))
  | _ -> Ok ()

let check_val_type modul (t : Binary.val_type) =
  match t with
  | Ref_type (_, ht) -> check_heap_type modul ht
  | Num_type _ -> Ok ()

(* [align] is the log2 of the alignment, [max_align] is in bytes. *)
let check_memarg ~is_i64 ({ align; offset } : memarg) max_align =
  let* () =
    if Int32.lt_u 4l align || Int32.lt max_align (Int32.shl 1l align) then
      Error `Alignment_too_large
    else Ok ()
  in
  if (not is_i64) && Int64.lt_u 0xffff_ffffL offset then
    Error `Offset_out_of_range
  else Ok ()

module Env = struct
  type local =
    { typ : typ
    ; param : bool
    ; init : bool
    }

  type t =
    { locals : local Index.Map.t
    ; result_type : result_type
    ; blocks : typ list list
    ; modul : Module.t
    ; refs : (int, unit) Hashtbl.t
    }

  let type_get_sub i m =
    match Module.get_type i m with
    | None -> Error (`Unknown_type (Text.Raw i))
    | Some sub -> Ok sub

  let type_get i m =
    match Module.get_type i m with
    | None -> Error (`Unknown_type (Text.Raw i))
    | Some { ct = Def_func_t ty; _ } -> Ok ty
    | Some _ ->
      Error
        (`Type_mismatch
           (Fmt.str "expected a simple function type at index %d" i) )

  let type_get_struct i m =
    match Module.get_type i m with
    | None -> Error (`Unknown_type (Text.Raw i))
    | Some { ct = Def_struct_t fields; _ } -> Ok fields
    | Some _ ->
      Error
        (`Type_mismatch (Fmt.str "expected a simple struct type at index %d" i))

  let get_struct_field fields fid =
    match List.nth_opt fields fid with
    | None -> Error (`Type_mismatch (Fmt.str "field index %d out of bounds" fid))
    | Some (_, ft) -> Ok ft

  let type_get_array i m =
    match Module.get_type i m with
    | None -> Error (`Unknown_type (Text.Raw i))
    | Some { ct = Def_array_t ft; _ } -> Ok ft
    | Some _ ->
      Error
        (`Type_mismatch (Fmt.str "expected a simple array type at index %d" i))

  let local_get i env =
    match Index.Map.find_opt i env.locals with
    | None -> Error (`Unknown_local (Text.Raw i))
    | Some v -> Ok v

  let local_set_init i env =
    match Index.Map.find_opt i env.locals with
    | None -> Error (`Unknown_local (Text.Raw i))
    | Some ({ param = false; init = false; _ } as t) ->
      Ok { env with locals = Index.Map.add i { t with init = true } env.locals }
    | _ -> Ok env

  let global_get i modul =
    if i >= Array.length modul.global then Error (`Unknown_global (Text.Raw i))
    else
      match modul.global.(i) with
      | Origin.Local { typ; _ } | Imported { typ; _ } -> Ok typ

  let func_get i modul =
    if i >= Array.length modul.func then Error (`Unknown_func (Text.Raw i))
    else
      match modul.func.(i) with
      | Origin.Local { Func.type_f = _, t; _ } | Imported { typ = _, t; _ } ->
        Ok t

  let block_type_get i env =
    match List.nth_opt env.blocks i with
    | None -> Error (`Unknown_label (Text.Raw i))
    | Some bt -> Ok bt

  let table_type_get i (modul : Module.t) =
    if i >= Array.length modul.table then Error (`Unknown_table (Text.Raw i))
    else
      match modul.table.(i) with
      | Origin.Local { typ = _, t; _ } | Imported { typ = _, t; _ } -> Ok t

  let elem_type_get i modul =
    if i >= Array.length modul.elem then Error (`Unknown_elem (Text.Raw i))
    else match modul.elem.(i) with value -> Ok value.typ

  let tag_get i modul =
    if i >= Array.length modul.tag then Error (`Unknown_tag (Text.Raw i))
    else
      match modul.tag.(i) with
      | Origin.Local { typ; _ } -> Ok typ
      | Imported { typ; _ } -> Ok typ

  let make ~params ~locals ~modul ~result_type ~refs =
    let cnt, l =
      List.fold_left
        (fun (cnt, l) (_, typ) ->
          let typ = typ_of_val_type typ in
          (cnt + 1, Index.Map.add cnt { typ; param = true; init = false } l) )
        (0, Index.Map.empty) params
    in
    let _, l =
      List.fold_left
        (fun (cnt, l) (_, typ) ->
          let typ = typ_of_val_type typ in
          (cnt + 1, Index.Map.add cnt { typ; param = false; init = false } l) )
        (cnt, l) locals
    in
    { locals = l; modul; result_type; blocks = []; refs }
end

type stack = typ list

let i32 = Num_type I32

let i64 = Num_type I64

let f32 = Num_type F32

let f64 = Num_type F64

let v128 = Num_type V128

let any = Any

(* [(ref exn)] *)
let ref_exn = Ref_type (Text.No_null, Binary.Exn_ht)

(* [(ref null exn)] *)
let exnref = Ref_type (Text.Null, Binary.Exn_ht)

let itype = function Text.S32 -> i32 | S64 -> i64

let ftype = function Text.S32 -> f32 | S64 -> f64

let unpack_storage_type st =
  match st with Val_type vt -> typ_of_val_type vt | Pack_type _ -> i32

let is_subtype_storage_type src dst =
  match (src, dst) with
  | Pack_type I8, Pack_type I8 | Pack_type I16, Pack_type I16 -> true
  | Val_type v1, Val_type v2 -> is_subtype_val_type v1 v2
  | _ -> false

(* https://webassembly.github.io/gc/core/valid/types.html#id2 *)
let is_defaultable : storage_type -> bool = function
  | Val_type (Ref_type (No_null, _)) -> false
  | _ -> true

let get_func_type_id (env : Env.t) i =
  match env.modul.func.(i) with
  | Origin.Local { type_f = idx, _; _ } | Imported { typ = idx, _; _ } -> idx

let modul_type_groups (modul : Module.t) =
  Binary.compute_type_groups modul.type_defs (Array.length modul.types)

(* TODO: move type matching functions outside of the stack module? *)
module Stack : sig
  type t = typ list

  val drop : t -> t Result.t

  val pop : ?subtype:bool -> Module.t -> t -> t -> t Result.t

  val push : t -> t -> t Result.t

  val pop_push : Module.t -> block_type -> t -> t Result.t

  val pop_ref : t -> (typ * t) Result.t

  val equal : Module.t -> t -> t -> bool Result.t

  val match_heap_type :
       ?subtype:bool
    -> Module.t
    -> expected:heap_type
    -> got:heap_type
    -> bool Result.t

  val match_ref_type :
       ?subtype:bool
    -> Module.t
    -> expected:ref_type
    -> got:ref_type
    -> bool Result.t

  val match_types :
    ?subtype:bool -> Module.t -> expected:typ -> got:typ -> bool Result.t

  val pp : t Fmt.t

  val match_prefix :
    ?subtype:bool -> Module.t -> prefix:t -> stack:t -> t option Result.t
end = struct
  type t = typ list

  let pp fmt (s : stack) = pf fmt "[%a]" pp_typ_list s

  let match_num_type (required : Text.num_type) (got : Text.num_type) =
    match (required, got) with
    | I32, I32 -> Ok true
    | I64, I64 -> Ok true
    | F32, F32 -> Ok true
    | F64, F64 -> Ok true
    | V128, V128 -> Ok true
    | _, _ -> Ok false

  let is_typeuse_subtype modul ~expected ~got =
    let tg = modul_type_groups modul in
    Binary.is_subtype modul.types tg modul.types tg ~got ~expected

  let match_heap_type ?(subtype = false) modul ~expected ~got =
    match (got, expected) with
    | Func_ht, Func_ht
    | Extern_ht, Extern_ht
    | Any_ht, Any_ht
    | Eq_ht, Eq_ht
    | I31_ht, I31_ht
    | Struct_ht, Struct_ht
    | Array_ht, Array_ht
    | None_ht, None_ht
    | NoFunc_ht, NoFunc_ht
    | Exn_ht, Exn_ht
    | NoExn_ht, NoExn_ht
    | NoExtern_ht, NoExtern_ht ->
      Ok true
    | TypeUse got, TypeUse expected ->
      Ok (is_typeuse_subtype modul ~expected ~got)
    | TypeUse id, Func_ht when subtype ->
      begin match Env.type_get_sub id modul with
      | Ok { ct = Def_func_t _; _ } -> Ok true
      | _ -> Ok false
      end
    | TypeUse id, Struct_ht when subtype ->
      begin match Env.type_get_sub id modul with
      | Ok { ct = Def_struct_t _; _ } -> Ok true
      | _ -> Ok false
      end
    | TypeUse id, Array_ht when subtype ->
      begin match Env.type_get_sub id modul with
      | Ok { ct = Def_array_t _; _ } -> Ok true
      | _ -> Ok false
      end
    | TypeUse id, (Eq_ht | Any_ht) when subtype ->
      begin match Env.type_get_sub id modul with
      | Ok { ct = Def_struct_t _ | Def_array_t _; _ } -> Ok true
      | _ -> Ok false
      end
    | NoFunc_ht, (TypeUse _ | Func_ht)
    | None_ht, (I31_ht | Struct_ht | Array_ht | Eq_ht | Any_ht)
    | (I31_ht | Struct_ht | Array_ht), (Eq_ht | Any_ht)
    | Eq_ht, Any_ht
    | NoExn_ht, Exn_ht
    | NoExtern_ht, Extern_ht
      when subtype ->
      Ok true
    | _ -> Ok false

  let match_ref_type ?(subtype = false) modul ~expected ~got =
    match (expected, got) with
    | ((Text.Null : Text.nullable), expected), (Text.No_null, got)
    | (Text.No_null, expected), (Text.No_null, got)
    | (Text.Null, expected), (Text.Null, got) ->
      match_heap_type ~subtype modul ~expected ~got
    | (Text.No_null, _), (Text.Null, _) ->
      Error
        (`Type_mismatch
           (Fmt.str "match_ref_type Expected %a got %a" pp_ref_type expected
              pp_ref_type got ) )

  let match_types ?subtype env ~expected ~got =
    match (expected, got) with
    | Something, _ | _, Something -> Ok true
    | Any, _ | _, Any -> Ok true
    | Num_type expected, Num_type got -> match_num_type expected got
    | Ref_type expected, Ref_type got ->
      match_ref_type ?subtype env ~expected ~got
    | (Ref_type _ | Bot_ref), Bot_ref | Bot_ref, Ref_type _ -> Ok true
    | Num_type _, (Ref_type _ | Bot_ref) | (Ref_type _ | Bot_ref), Num_type _ ->
      Ok false

  let rec equal env s s' =
    match (s, s') with
    | [], s | s, [] -> Ok (List.for_all (function Any -> true | _ -> false) s)
    | Any :: tl, Any :: tl' ->
      let* b = equal env tl s' in
      if b then Ok true else equal env s tl'
    | Any :: tl, hd :: tl' | hd :: tl', Any :: tl ->
      let* b = equal env tl (hd :: tl') in
      if b then Ok true else equal env (Any :: tl) tl'
    | hd :: tl, hd' :: tl' ->
      let* b = match_types ~subtype:true env ~expected:hd ~got:hd' in
      if not b then Ok false else equal env tl tl'

  let rec match_prefix ?(subtype = true) modul ~prefix ~stack :
    t option Result.t =
    match (prefix, stack) with
    | [], stack -> Ok (Some stack)
    | _hd :: _tl, [] -> Ok None
    | _hd :: tl, Any :: tl' ->
      let* m2 = match_prefix ~subtype modul ~prefix:tl ~stack in
      begin match m2 with
      | None -> match_prefix ~subtype modul ~prefix ~stack:tl'
      | _ -> Ok m2
      end
    | hd :: tl, hd' :: tl' ->
      let* b = match_types ~subtype modul ~expected:hd ~got:hd' in
      if b then match_prefix ~subtype modul ~prefix:tl ~stack:tl' else Ok None

  let pop ?(subtype = true) env required stack =
    match match_prefix ~subtype env ~prefix:required ~stack with
    | Ok None ->
      let msg = Fmt.str "expected %a but stack is %a" pp required pp stack in
      Error (`Type_mismatch msg)
    | Ok (Some stack) -> Ok stack
    | Error e -> Error e

  let pop_ref = function
    | ((Ref_type _ | Bot_ref) as typ) :: tl -> Ok (typ, tl)
    | (Something as typ) :: tl -> Ok (typ, tl)
    | (Any as typ) :: _ as stack -> Ok (typ, stack)
    | _ -> Error (`Type_mismatch "pop_ref")

  let drop stack =
    match stack with
    | [] -> Error (`Type_mismatch "drop")
    | Any :: _ -> Ok [ Any ]
    | _ :: tl -> Ok tl

  let push t stack = Result.ok @@ t @ stack

  let pop_push modul ((_, (pt, rt)) : block_type) stack =
    let pt, rt = (List.rev_map typ_of_pt pt, List.rev_map typ_of_val_type rt) in
    let* stack = pop modul pt stack in
    push rt stack
end

let typ_equal modul ~expected ~got =
  match (expected, got) with
  | Num_type t1, Num_type t2 -> Ok (Text.num_type_eq t1 t2)
  | Ref_type expected, Ref_type got ->
    let+ b = Stack.match_ref_type ~subtype:true modul ~expected ~got in
    b
  | (Ref_type _ | Bot_ref), Bot_ref | Bot_ref, Ref_type _ -> Ok true
  | Any, _ | _, Any -> Ok true
  | Something, _ | _, Something -> Ok true
  | _, _ -> Ok false

let is_func_type modul (ref_type : ref_type) =
  match ref_type with
  | _, Func_ht -> true
  | _, TypeUse id -> (
    match Module.get_type id modul with
    | Some { ct = Def_func_t _; _ } -> true
    | _ -> false )
  | _ -> false

(* Checks that [t] is in the same hierarchy as [ht]. *)
let check_hierarchy modul ht t msg =
  match t with
  | Ref_type (_, got) ->
    let expected =
      match ht with
      | Func_ht | NoFunc_ht -> Func_ht
      | Exn_ht | NoExn_ht -> Exn_ht
      | Extern_ht | NoExtern_ht -> Extern_ht
      | TypeUse _ when is_func_type modul (Null, ht) -> Func_ht
      | _ -> Any_ht
    in
    let* ok = Stack.match_heap_type ~subtype:true modul ~expected ~got in
    if ok then Ok () else Error (`Type_mismatch msg)
  | _ -> Ok ()

let ref_type_as_non_null t =
  match t with
  | Ref_type (_, rt) -> Ok (Ref_type (No_null, rt))
  | Bot_ref | Any | Something -> Ok Bot_ref
  | _ -> assert false

let ref_type_diff (n1, ht1) (n2, _ht2) =
  match (n2 : Text.nullable) with Null -> (Text.No_null, ht1) | _ -> (n1, ht1)

let typecheck_i32_instr (env : Env.t) stack = function
  | (Const _ : Binary.i32_instr) ->
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | (Clz : Binary.i32_instr) | Ctz | Popcnt | Eqz | Extend8_s | Extend16_s ->
    (* Unary operators + Test operators *)
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Add | Sub | Mul | Div_s | Div_u | Rem_s | Rem_u | And | Or | Xor | Shl
  | Shr_s | Shr_u | Rotl | Rotr ->
    (* Binary operators *)
    let* stack = Stack.pop env.modul [ i32; i32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Eq | Ne | Lt_s | Lt_u | Gt_s | Gt_u | Le_s | Le_u | Ge_s | Ge_u ->
    (* Relation operators *)
    let* stack = Stack.pop env.modul [ i32; i32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Load8_s (id, memarg) | Load8_u (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 1l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Load16_s (id, memarg) | Load16_u (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 2l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Load (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 4l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Store8 (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 1l in
    let+ stack = Stack.pop env.modul [ i32; i32 ] stack in
    (env, stack)
  | Store16 (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 2l in
    let+ stack = Stack.pop env.modul [ i32; i32 ] stack in
    (env, stack)
  | Store (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 4l in
    let+ stack = Stack.pop env.modul [ i32; i32 ] stack in
    (env, stack)
  | Reinterpret_f fnn
  | Trunc_f_s fnn
  | Trunc_f_u fnn
  | Trunc_sat_f_s fnn
  | Trunc_sat_f_u fnn ->
    let* stack = Stack.pop env.modul [ ftype fnn ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Wrap_i64 ->
    let* stack = Stack.pop env.modul [ i64 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)

let typecheck_i64_instr (env : Env.t) stack = function
  | (Const _ : Binary.i64_instr) ->
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | (Clz : Binary.i64_instr)
  | Ctz | Popcnt | Extend8_s | Extend16_s | Extend32_s ->
    (* Unary operators *)
    let* stack = Stack.pop env.modul [ i64 ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | Eqz ->
    (* Test operators *)
    let* stack = Stack.pop env.modul [ i64 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Add | Sub | Mul | Div_s | Div_u | Rem_s | Rem_u | And | Or | Xor | Shl
  | Shr_s | Shr_u | Rotl | Rotr ->
    (* Binary operators *)
    let* stack = Stack.pop env.modul [ i64; i64 ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | Eq | Ne | Lt_s | Lt_u | Gt_s | Gt_u | Le_s | Le_u | Ge_s | Ge_u ->
    (* Relation operators *)
    let* stack = Stack.pop env.modul [ i64; i64 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Load8_s (id, memarg) | Load8_u (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 1l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | Load16_s (id, memarg) | Load16_u (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 2l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | Load32_s (id, memarg) | Load32_u (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 4l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | Load (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 8l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | Store8 (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 1l in
    let+ stack = Stack.pop env.modul [ i64; i32 ] stack in
    (env, stack)
  | Store16 (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 2l in
    let+ stack = Stack.pop env.modul [ i64; i32 ] stack in
    (env, stack)
  | Store32 (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 4l in
    let+ stack = Stack.pop env.modul [ i64; i32 ] stack in
    (env, stack)
  | Store (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 8l in
    let+ stack = Stack.pop env.modul [ i64; i32 ] stack in
    (env, stack)
  | Reinterpret_f fnn
  | Trunc_f_s fnn
  | Trunc_sat_f_s fnn
  | Trunc_f_u fnn
  | Trunc_sat_f_u fnn ->
    let* stack = Stack.pop env.modul [ ftype fnn ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)
  | Extend_i32_s | Extend_i32_u ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i64 ] stack in
    (env, stack)

let typecheck_f32_instr (env : Env.t) stack = function
  | (Const _ : Binary.f32_instr) ->
    let+ stack = Stack.push [ f32 ] stack in
    (env, stack)
  | Abs | Neg | Sqrt | Ceil | Floor | Trunc | Nearest ->
    (* Unary operators *)
    let* stack = Stack.pop env.modul [ f32 ] stack in
    let+ stack = Stack.push [ f32 ] stack in
    (env, stack)
  | Add | Sub | Mul | Div | Min | Max | Copysign ->
    (* Binary operators *)
    let* stack = Stack.pop env.modul [ f32; f32 ] stack in
    let+ stack = Stack.push [ f32 ] stack in
    (env, stack)
  | Eq | Ne | Lt | Gt | Le | Ge ->
    (* Relation operators *)
    let* stack = Stack.pop env.modul [ f32; f32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Load (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 4l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ f32 ] stack in
    (env, stack)
  | Store (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 4l in
    let+ stack = Stack.pop env.modul [ f32; i32 ] stack in
    (env, stack)
  | Reinterpret_i inn | Convert_i_s inn | Convert_i_u inn ->
    let* stack = Stack.pop env.modul [ itype inn ] stack in
    let+ stack = Stack.push [ f32 ] stack in
    (env, stack)
  | Demote_f64 ->
    let* stack = Stack.pop env.modul [ f64 ] stack in
    let+ stack = Stack.push [ f32 ] stack in
    (env, stack)

let typecheck_f64_instr (env : Env.t) stack = function
  | (Const _ : Binary.f64_instr) ->
    let+ stack = Stack.push [ f64 ] stack in
    (env, stack)
  | Abs | Neg | Sqrt | Ceil | Floor | Trunc | Nearest ->
    (* Unary operators *)
    let* stack = Stack.pop env.modul [ f64 ] stack in
    let+ stack = Stack.push [ f64 ] stack in
    (env, stack)
  | Add | Sub | Mul | Div | Min | Max | Copysign ->
    (* Binary operators *)
    let* stack = Stack.pop env.modul [ f64; f64 ] stack in
    let+ stack = Stack.push [ f64 ] stack in
    (env, stack)
  | Eq | Ne | Lt | Gt | Le | Ge ->
    (* Relation operators *)
    let* stack = Stack.pop env.modul [ f64; f64 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Load (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 8l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ f64 ] stack in
    (env, stack)
  | Store (id, memarg) ->
    let* is_i64 = check_mem env.modul id in
    let* () = check_memarg ~is_i64 memarg 8l in
    let+ stack = Stack.pop env.modul [ f64; i32 ] stack in
    (env, stack)
  | Reinterpret_i inn ->
    let* stack = Stack.pop env.modul [ itype inn ] stack in
    let+ stack = Stack.push [ f64 ] stack in
    (env, stack)
  | Convert_i_s inn | Convert_i_u inn ->
    let* stack = Stack.pop env.modul [ itype inn ] stack in
    let+ stack = Stack.push [ f64 ] stack in
    (env, stack)
  | Promote_f32 ->
    let* stack = Stack.pop env.modul [ f32 ] stack in
    let+ stack = Stack.push [ f64 ] stack in
    (env, stack)

let typecheck_v128_instr (env : Env.t) stack = function
  | (Const _ : Binary.v128_instr) ->
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Not ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Any_true ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | And | Or | Xor | Andnot ->
    let* stack = Stack.pop env.modul [ v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Bitselect ->
    let* stack = Stack.pop env.modul [ v128; v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Load (indice, memarg) ->
    let* is_i64 = check_mem env.modul indice in
    let* () = check_memarg ~is_i64 memarg 16l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Load16x4_s (indice, memarg) | Load16x4_u (indice, memarg) ->
    let* is_i64 = check_mem env.modul indice in
    let* () = check_memarg ~is_i64 memarg 8l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Store (indice, memarg) | Store32_zero (indice, memarg) ->
    let* is_i64 = check_mem env.modul indice in
    let* () = check_memarg ~is_i64 memarg 16l in
    let+ stack = Stack.pop env.modul [ v128; i32 ] stack in
    (env, stack)
  | Load8x8_s (indice, memarg)
  | Load8x8_u (indice, memarg)
  | Load32x2_s (indice, memarg)
  | Load32x2_u (indice, memarg)
  | Load64_splat (indice, memarg)
  | Load64_zero (indice, memarg) ->
    let* is_i64 = check_mem env.modul indice in
    let* () = check_memarg ~is_i64 memarg 8l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Load64_lane (indice, memarg, lane) ->
    if lane >= 2 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 8l in
      let* stack = Stack.pop env.modul [ v128; i32 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)
  | Store64_lane (indice, memarg, lane) ->
    if lane >= 2 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 8l in
      let+ stack = Stack.pop env.modul [ v128; i32 ] stack in
      (env, stack)
  | Load32_splat (indice, memarg) | Load32_zero (indice, memarg) ->
    let* is_i64 = check_mem env.modul indice in
    let* () = check_memarg ~is_i64 memarg 4l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Load32_lane (indice, memarg, lane) ->
    if lane >= 4 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 4l in
      let* stack = Stack.pop env.modul [ v128; i32 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)
  | Store32_lane (indice, memarg, lane) ->
    if lane >= 4 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 4l in
      let+ stack = Stack.pop env.modul [ v128; i32 ] stack in
      (env, stack)
  | Load16_splat (indice, memarg) ->
    let* is_i64 = check_mem env.modul indice in
    let* () = check_memarg ~is_i64 memarg 2l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Load16_lane (indice, memarg, lane) ->
    if lane >= 8 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 2l in
      let* stack = Stack.pop env.modul [ v128; i32 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)
  | Store16_lane (indice, memarg, lane) ->
    if lane >= 8 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 2l in
      let+ stack = Stack.pop env.modul [ v128; i32 ] stack in
      (env, stack)
  | Load8_splat (indice, memarg) ->
    let* is_i64 = check_mem env.modul indice in
    let* () = check_memarg ~is_i64 memarg 1l in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Load8_lane (indice, memarg, lane) ->
    if lane >= 16 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 1l in
      let* stack = Stack.pop env.modul [ v128; i32 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)
  | Store8_lane (indice, memarg, lane) ->
    if lane >= 16 then Fmt.error_msg "invalid lane index"
    else
      let* is_i64 = check_mem env.modul indice in
      let* () = check_memarg ~is_i64 memarg 1l in
      let+ stack = Stack.pop env.modul [ v128; i32 ] stack in
      (env, stack)

let typecheck_i8x16_instr (env : Env.t) stack = function
  | (Add : Text.i8x16_instr)
  | Sub | Eq | Ne | Lt_s | Lt_u | Gt_s | Gt_u | Le_s | Le_u | Ge_s | Ge_u
  | Swizzle | Min_s | Min_u | Max_s | Max_u | Add_sat_s | Add_sat_u | Sub_sat_s
  | Sub_sat_u | Avgr_u | Narrow_i16x8_s | Narrow_i16x8_u ->
    let* stack = Stack.pop env.modul [ v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Shl | Shr_s | Shr_u ->
    let* stack = Stack.pop env.modul [ i32; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Shuffle indices ->
    if Array.exists (fun i -> i >= 32) indices then
      Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ v128; v128 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)
  | Splat ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Bitmask | All_true ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Abs | Neg | Popcnt ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Extract_lane_s lane | Extract_lane_u lane ->
    if lane >= 16 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ v128 ] stack in
      let+ stack = Stack.push [ i32 ] stack in
      (env, stack)
  | Replace_lane lane ->
    if lane >= 16 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ i32; v128 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)

let typecheck_i16x8_instr (env : Env.t) stack = function
  | (Add : Text.i16x8_instr)
  | Sub | Mul | Eq | Ne | Lt_s | Lt_u | Gt_s | Gt_u | Le_s | Le_u | Ge_s | Ge_u
  | Add_sat_s | Add_sat_u | Sub_sat_s | Sub_sat_u | Min_s | Min_u | Max_s
  | Max_u | Avgr_u | Extmul_low_i8x16_s | Extmul_low_i8x16_u
  | Extmul_high_i8x16_s | Extmul_high_i8x16_u | Q15mulr_sat_s | Narrow_i32x4_s
  | Narrow_i32x4_u ->
    let* stack = Stack.pop env.modul [ v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Shl | Shr_s | Shr_u ->
    let* stack = Stack.pop env.modul [ i32; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Neg | Abs | Extadd_pairwise_i8x16_s | Extadd_pairwise_i8x16_u
  | Extend_low_i8x16_s | Extend_low_i8x16_u | Extend_high_i8x16_s
  | Extend_high_i8x16_u ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | All_true | Bitmask ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Splat ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Extract_lane_s i | Extract_lane_u i ->
    if i >= 8 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ v128 ] stack in
      let+ stack = Stack.push [ i32 ] stack in
      (env, stack)
  | Replace_lane i ->
    if i >= 8 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ i32; v128 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)

let typecheck_i32x4_instr (env : Env.t) stack = function
  | (Add : Text.i32x4_instr)
  | Sub | Mul | Lt_s | Lt_u | Gt_s | Gt_u | Le_s | Le_u | Ge_s | Ge_u | Eq | Ne
  | Min_s | Min_u | Max_s | Max_u | Dot_i16x8_s | Extmul_low_i16x8_s
  | Extmul_low_i16x8_u | Extmul_high_i16x8_s | Extmul_high_i16x8_u ->
    let* stack = Stack.pop env.modul [ v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Shl | Shr_s | Shr_u ->
    let* stack = Stack.pop env.modul [ i32; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Splat ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Extract_lane i ->
    if i >= 4 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ v128 ] stack in
      let+ stack = Stack.push [ i32 ] stack in
      (env, stack)
  | Replace_lane i ->
    if i >= 4 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ i32; v128 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)
  | Extend_low_i16x8_s | Extend_high_i16x8_s | Extend_low_i16x8_u
  | Extend_high_i16x8_u | Trunc_sat_f32x4_s | Trunc_sat_f32x4_u
  | Trunc_sat_f64x2_s_zero | Trunc_sat_f64x2_u_zero | Neg | Abs
  | Extadd_pairwise_i16x8_s | Extadd_pairwise_i16x8_u ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | All_true | Bitmask ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)

let typecheck_i64x2_instr (env : Env.t) stack = function
  | (Add : Text.i64x2_instr)
  | Sub | Mul | Eq | Ne | Lt_s | Gt_s | Le_s | Ge_s | Extmul_low_i32x4_s
  | Extmul_low_i32x4_u | Extmul_high_i32x4_s | Extmul_high_i32x4_u ->
    let* stack = Stack.pop env.modul [ v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Shl | Shr_s | Shr_u ->
    let* stack = Stack.pop env.modul [ i32; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Splat ->
    let* stack = Stack.pop env.modul [ i64 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Extend_low_i32x4_s | Extend_low_i32x4_u | Extend_high_i32x4_s
  | Extend_high_i32x4_u | Abs | Neg ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | All_true | Bitmask ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Extract_lane i ->
    if i >= 2 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ v128 ] stack in
      let+ stack = Stack.push [ i64 ] stack in
      (env, stack)
  | Replace_lane i ->
    if i >= 2 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ i64; v128 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)

let typecheck_f32x4_instr (env : Env.t) stack = function
  | (Abs : Text.f32x4_instr)
  | Ceil | Floor | Trunc | Nearest | Neg | Sqrt | Convert_i32x4_s
  | Convert_i32x4_u | Convert_low_i32x4_s | Convert_low_i32x4_u
  | Convert_high_i32x4_s | Convert_high_i32x4_u | Demote_f64x2_zero ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Add | Sub | Mul | Div | Eq | Ne | Lt | Gt | Le | Ge | Min | Max | Pmin
  | Pmax ->
    let* stack = Stack.pop env.modul [ v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Splat ->
    let* stack = Stack.pop env.modul [ f32 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Extract_lane i ->
    if i >= 4 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ v128 ] stack in
      let+ stack = Stack.push [ f32 ] stack in
      (env, stack)
  | Replace_lane i ->
    if i >= 4 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ f32; v128 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)

let typecheck_f64x2_instr (env : Env.t) stack = function
  | (( Abs | Ceil | Floor | Trunc | Nearest | Neg | Sqrt | Convert_low_i32x4_s
     | Convert_low_i32x4_u | Convert_high_i32x4_s | Convert_high_i32x4_u
     | Promote_low_f32x4 ) :
      Text.f64x2_instr ) ->
    let* stack = Stack.pop env.modul [ v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Add | Sub | Mul | Div | Eq | Ne | Lt | Gt | Le | Ge | Min | Max | Pmin
  | Pmax ->
    let* stack = Stack.pop env.modul [ v128; v128 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Splat ->
    let* stack = Stack.pop env.modul [ f64 ] stack in
    let+ stack = Stack.push [ v128 ] stack in
    (env, stack)
  | Extract_lane i ->
    if i >= 2 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ v128 ] stack in
      let+ stack = Stack.push [ f64 ] stack in
      (env, stack)
  | Replace_lane i ->
    if i >= 2 then Fmt.error_msg "invalid lane index"
    else
      let* stack = Stack.pop env.modul [ f64; v128 ] stack in
      let+ stack = Stack.push [ v128 ] stack in
      (env, stack)

let typecheck_ref_instr (env : Env.t) stack = function
  | Is_null ->
    let* _, stack = Stack.pop_ref stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | As_non_null ->
    let* t, stack = Stack.pop_ref stack in
    let* t = ref_type_as_non_null t in
    let+ stack = Stack.push [ t ] stack in
    (env, stack)
  | Null rt ->
    let* () = check_heap_type env.modul rt in
    let+ stack = Stack.push [ Ref_type (Null, rt) ] stack in
    (env, stack)
  | Func i ->
    if not @@ Hashtbl.mem env.refs i then Error `Undeclared_function_reference
    else
      begin match get_func_type_id env i with
      | None -> assert false
      | Some id ->
        let+ stack = Stack.push [ Ref_type (Text.No_null, TypeUse id) ] stack in
        (env, stack)
      end
  | Eq ->
    let* stack =
      Stack.pop env.modul
        [ Ref_type (Null, Eq_ht); Ref_type (Null, Eq_ht) ]
        stack
    in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Test (_, ht) ->
    let* () = check_heap_type env.modul ht in
    let* t, stack = Stack.pop_ref stack in
    let* () = check_hierarchy env.modul ht t "ref.test" in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Cast rt ->
    let* () = check_heap_type env.modul (snd rt) in
    let* t, stack = Stack.pop_ref stack in
    let* () = check_hierarchy env.modul (snd rt) t "ref.cast" in
    let+ stack = Stack.push [ Ref_type rt ] stack in
    (env, stack)

let typecheck_local_instr env stack : Binary.local_instr -> _ = function
  | Get i ->
    let* { typ = t; param; init } = Env.local_get i env in
    let* () =
      if (not param) && not init then
        let no_def_value =
          match t with Ref_type (No_null, _) -> true | _ -> false
        in
        if no_def_value then Error (`Uninitialized_local i) else Ok ()
      else Ok ()
    in
    let+ stack = Stack.push [ t ] stack in
    (env, stack)
  | Set i ->
    let* { typ = t; _ } = Env.local_get i env in
    let* env = Env.local_set_init i env in
    let+ stack = Stack.pop env.modul [ t ] stack in
    (env, stack)
  | Tee i ->
    let* { typ = t; _ } = Env.local_get i env in
    let* env = Env.local_set_init i env in
    let* stack = Stack.pop env.modul [ t ] stack in
    let+ stack = Stack.push [ t ] stack in
    (env, stack)

let typecheck_global_instr (env : Env.t) stack : Binary.global_instr -> _ =
  function
  | Get i ->
    let* _mut, t = Env.global_get i env.modul in
    let t = typ_of_val_type t in
    let+ stack = Stack.push [ t ] stack in
    (env, stack)
  | Set i ->
    let* mut, t = Env.global_get i env.modul in
    let* () =
      match mut with Var -> Ok () | Const -> Error `Global_is_immutable
    in
    let t = typ_of_val_type t in
    let+ stack = Stack.pop env.modul [ t ] stack in
    (env, stack)

let typecheck_table_instr (env : Env.t) stack :
  table_instr -> (Env.t * Stack.t, Owi__Result.err) result = function
  | Get i ->
    let* t = Env.table_type_get i env.modul in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ Ref_type t ] stack in
    (env, stack)
  | Set i ->
    let* t = Env.table_type_get i env.modul in
    let+ stack = Stack.pop env.modul [ Ref_type t; i32 ] stack in
    (env, stack)
  | Init (ti, ei) ->
    let* _, table_typ = Env.table_type_get ti env.modul in
    let* _, elem_typ = Env.elem_type_get ei env.modul in
    let* b =
      Stack.match_heap_type ~subtype:true env.modul ~expected:table_typ
        ~got:elem_typ
    in
    if not b then Error (`Type_mismatch "table_init")
    else
      let+ stack = Stack.pop env.modul [ i32; i32; i32 ] stack in
      (env, stack)
  | Copy (id1, id2) ->
    let* _null1, typ1 = Env.table_type_get id1 env.modul in
    let* _null2, typ2 = Env.table_type_get id2 env.modul in
    let* b =
      Stack.match_heap_type ~subtype:true env.modul ~expected:typ1 ~got:typ2
    in
    if not b then Error (`Type_mismatch "table_copy")
    else
      let+ stack = Stack.pop env.modul [ i32; i32; i32 ] stack in
      (env, stack)
  | Fill i ->
    let* t = Env.table_type_get i env.modul in
    let+ stack = Stack.pop env.modul [ i32; Ref_type t; i32 ] stack in
    (env, stack)
  | Grow i ->
    let* t = Env.table_type_get i env.modul in
    let* stack = Stack.pop env.modul [ i32; Ref_type t ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Size i ->
    let* _null, _t = Env.table_type_get i env.modul in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)

let typecheck_elem_instr (env : Env.t) stack : Binary.elem_instr -> _ = function
  | Drop id ->
    let+ _elem_typ = Env.elem_type_get id env.modul in
    (env, stack)

let typecheck_memory_instr (env : Env.t) stack = function
  | Grow id ->
    let* (_ : bool) = check_mem env.modul id in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Size id ->
    let* (_ : bool) = check_mem env.modul id in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Copy (id1, id2) ->
    let* (_ : bool) = check_mem env.modul id1 in
    let* (_ : bool) = check_mem env.modul id2 in
    let+ stack = Stack.pop env.modul [ i32; i32; i32 ] stack in
    (env, stack)
  | Fill id ->
    let* (_ : bool) = check_mem env.modul id in
    let+ stack = Stack.pop env.modul [ i32; i32; i32 ] stack in
    (env, stack)
  | Init (memidx, dataidx) ->
    let* (_ : bool) = check_mem env.modul memidx in
    let* () = check_data env.modul dataidx in
    let+ stack = Stack.pop env.modul [ i32; i32; i32 ] stack in
    (env, stack)

let typecheck_data_instr (env : Env.t) stack : Binary.data_instr -> _ = function
  | Drop id ->
    let+ () = check_data env.modul id in
    (env, stack)

let typecheck_i31_instr (env : Env.t) stack = function
  | (Ref : Text.i31_instr) ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ Ref_type (No_null, I31_ht) ] stack in
    (env, stack)
  | Get_s | Get_u ->
    let* stack = Stack.pop env.modul [ Ref_type (Null, I31_ht) ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)

let typecheck_struct_instr (env : Env.t) stack = function
  | (New id : Binary.struct_instr) ->
    let* fields = Env.type_get_struct id env.modul in
    let field_typs =
      List.rev_map (fun (_, (_, st)) -> unpack_storage_type st) fields
    in
    let* stack = Stack.pop env.modul field_typs stack in
    let+ stack = Stack.push [ Ref_type (No_null, TypeUse id) ] stack in
    (env, stack)
  | New_default id ->
    let* fields = Env.type_get_struct id env.modul in
    let* () =
      if List.for_all (fun (_, (_, st)) -> is_defaultable st) fields then Ok ()
      else
        Error
          (`Type_mismatch
             "struct.new_default: all field types must be defaultable" )
    in
    let+ stack = Stack.push [ Ref_type (No_null, TypeUse id) ] stack in
    (env, stack)
  | Get (id, fid) ->
    let* fields = Env.type_get_struct id env.modul in
    let* _, st = Env.get_struct_field fields fid in
    let* push_ty =
      match st with
      | Val_type vt -> Ok (typ_of_val_type vt)
      | Pack_type _ ->
        Error
          (`Type_mismatch
             "struct.get: packed field, use struct.get_s or struct.get_u" )
    in
    let* stack = Stack.pop env.modul [ Ref_type (Null, TypeUse id) ] stack in
    let+ stack = Stack.push [ push_ty ] stack in
    (env, stack)
  | Get_s (id, fid) | Get_u (id, fid) ->
    let* fields = Env.type_get_struct id env.modul in
    let* _, st = Env.get_struct_field fields fid in
    let* () =
      match st with
      | Pack_type _ -> Ok ()
      | Val_type _ ->
        Error (`Type_mismatch "struct.get_s/u: field must be a packed type")
    in
    let* stack = Stack.pop env.modul [ Ref_type (Null, TypeUse id) ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Set (id, fid) ->
    let* fields = Env.type_get_struct id env.modul in
    let* mut, st = Env.get_struct_field fields fid in
    let* () =
      match mut with Var -> Ok () | Const -> Error (`Msg "immutable field")
    in
    let val_ty = unpack_storage_type st in
    let+ stack =
      Stack.pop env.modul [ val_ty; Ref_type (Null, TypeUse id) ] stack
    in
    (env, stack)

let typecheck_array_instr (env : Env.t) stack = function
  | (New id : Binary.array_instr) ->
    let* _, st = Env.type_get_array id env.modul in
    let elem_ty = unpack_storage_type st in
    let* stack = Stack.pop env.modul [ i32; elem_ty ] stack in
    let+ stack = Stack.push [ Ref_type (No_null, TypeUse id) ] stack in
    (env, stack)
  | New_default id ->
    let* _, st = Env.type_get_array id env.modul in
    let* () =
      if is_defaultable st then Ok ()
      else
        Error
          (`Type_mismatch "array.new_default: element type must be defaultable")
    in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.push [ Ref_type (No_null, TypeUse id) ] stack in
    (env, stack)
  | New_fixed (id, n) ->
    let* _, st = Env.type_get_array id env.modul in
    let elem_ty = unpack_storage_type st in
    let n = Int32.to_int n in
    let* stack = Stack.pop env.modul (List.init n (fun _ -> elem_ty)) stack in
    let+ stack = Stack.push [ Ref_type (No_null, TypeUse id) ] stack in
    (env, stack)
  | New_data (id, did) ->
    let* _, st = Env.type_get_array id env.modul in
    let* () =
      match st with
      | Val_type (Ref_type _) ->
        Error
          (`Type_mismatch "array.new_data: elem type must be numeric or packed")
      | Val_type (Num_type _) | Pack_type _ -> Ok ()
    in
    let* () = check_data env.modul did in
    let* stack = Stack.pop env.modul [ i32; i32 ] stack in
    let+ stack = Stack.push [ Ref_type (No_null, TypeUse id) ] stack in
    (env, stack)
  | New_elem (id, eid) ->
    let* _, st = Env.type_get_array id env.modul in
    let* rt =
      match st with
      | Val_type (Ref_type rt) -> Ok rt
      | Val_type (Num_type _) | Pack_type _ ->
        Error
          (`Type_mismatch "array.new_elem: elem type must be a reference type")
    in
    let* rt' = Env.elem_type_get eid env.modul in
    let* ok =
      Stack.match_ref_type ~subtype:true env.modul ~expected:rt ~got:rt'
    in
    let* () =
      if ok then Ok ()
      else
        Error
          (`Type_mismatch
             "array.new_elem: element segment type is not a subtype of array \
              element type" )
    in
    let* stack = Stack.pop env.modul [ i32; i32 ] stack in
    let+ stack = Stack.push [ Ref_type (No_null, TypeUse id) ] stack in
    (env, stack)
  | Get id ->
    let* _, st = Env.type_get_array id env.modul in
    let* push_ty =
      match st with
      | Val_type vt -> Ok (typ_of_val_type vt)
      | Pack_type _ ->
        Error
          (`Type_mismatch
             "array.get: packed elem type, use array.get_s or array.get_u" )
    in
    let* stack =
      Stack.pop env.modul [ i32; Ref_type (Null, TypeUse id) ] stack
    in
    let+ stack = Stack.push [ push_ty ] stack in
    (env, stack)
  | Get_s id | Get_u id ->
    let* _, st = Env.type_get_array id env.modul in
    let* () =
      match st with
      | Pack_type _ -> Ok ()
      | Val_type _ ->
        Error (`Type_mismatch "array.get_s/u: elem type must be packed")
    in
    let* stack =
      Stack.pop env.modul [ i32; Ref_type (Null, TypeUse id) ] stack
    in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Set id ->
    let* mut, st = Env.type_get_array id env.modul in
    let* () =
      match mut with Var -> Ok () | Const -> Error (`Msg "immutable array")
    in
    let val_ty = unpack_storage_type st in
    let+ stack =
      Stack.pop env.modul [ val_ty; i32; Ref_type (Null, TypeUse id) ] stack
    in
    (env, stack)
  | Len ->
    let* stack = Stack.pop env.modul [ Ref_type (Null, Array_ht) ] stack in
    let+ stack = Stack.push [ i32 ] stack in
    (env, stack)
  | Fill id ->
    let* mut, st = Env.type_get_array id env.modul in
    let* () =
      match mut with Var -> Ok () | Const -> Error (`Msg "immutable array")
    in
    let val_ty = unpack_storage_type st in
    let+ stack =
      Stack.pop env.modul
        [ i32; val_ty; i32; Ref_type (Null, TypeUse id) ]
        stack
    in
    (env, stack)
  | Copy (dst_id, src_id) ->
    let* dst_mut, dst_ft = Env.type_get_array dst_id env.modul in
    let* _, src_ft = Env.type_get_array src_id env.modul in
    let* () =
      match dst_mut with Var -> Ok () | Const -> Error (`Msg "immutable array")
    in
    let* () =
      if is_subtype_storage_type src_ft dst_ft then Ok ()
      else Error (`Msg "array types do not match")
    in
    let+ stack =
      Stack.pop env.modul
        [ i32
        ; i32
        ; Ref_type (Null, TypeUse src_id)
        ; i32
        ; Ref_type (Null, TypeUse dst_id)
        ]
        stack
    in
    (env, stack)
  | Init_data (id, data_id) ->
    let* mut, st = Env.type_get_array id env.modul in
    let* () =
      match mut with Var -> Ok () | Const -> Error (`Msg "immutable array")
    in
    let* () =
      match st with
      | Val_type (Binary.Ref_type _) ->
        Error (`Msg "array type is not numeric or vector")
      | Val_type (Binary.Num_type _) | Pack_type _ -> Ok ()
    in
    let* () = check_data env.modul data_id in
    let+ stack =
      Stack.pop env.modul [ i32; i32; i32; Ref_type (Null, TypeUse id) ] stack
    in
    (env, stack)
  | Init_elem (id, elem_id) ->
    let* mut, st = Env.type_get_array id env.modul in
    let* () =
      match mut with Var -> Ok () | Const -> Error (`Msg "immutable array")
    in
    let* rt =
      match st with
      | Val_type (Binary.Ref_type rt) -> Ok rt
      | Val_type (Binary.Num_type _) | Pack_type _ ->
        Error
          (`Type_mismatch "array.init_elem: array type must be a reference type")
    in
    let* rt' = Env.elem_type_get elem_id env.modul in
    let* ok =
      Stack.match_ref_type ~subtype:true env.modul ~expected:rt ~got:rt'
    in
    let* () =
      if ok then Ok ()
      else
        Error
          (`Type_mismatch
             "array.init_elem: elem type is not a subtype of destination array \
              type" )
    in
    let+ stack =
      Stack.pop env.modul [ i32; i32; i32; Ref_type (Null, TypeUse id) ] stack
    in
    (env, stack)

let typecheck_simple_instruction (env : Env.t) (stack : stack) :
  simple_instruction -> (Env.t * stack) Result.t = function
  | I32 i -> typecheck_i32_instr env stack i
  | I64 i -> typecheck_i64_instr env stack i
  | F32 i -> typecheck_f32_instr env stack i
  | F64 i -> typecheck_f64_instr env stack i
  | V128 i -> typecheck_v128_instr env stack i
  | I8x16 i -> typecheck_i8x16_instr env stack i
  | I16x8 i -> typecheck_i16x8_instr env stack i
  | I32x4 i -> typecheck_i32x4_instr env stack i
  | I64x2 i -> typecheck_i64x2_instr env stack i
  | F32x4 i -> typecheck_f32x4_instr env stack i
  | F64x2 i -> typecheck_f64x2_instr env stack i
  | Ref i -> typecheck_ref_instr env stack i
  | Local i -> typecheck_local_instr env stack i
  | Global i -> typecheck_global_instr env stack i
  | Table i -> typecheck_table_instr env stack i
  | Elem i -> typecheck_elem_instr env stack i
  | Memory i -> typecheck_memory_instr env stack i
  | Data i -> typecheck_data_instr env stack i
  | Nop -> Ok (env, stack)
  | Drop ->
    let+ stack = Stack.drop stack in
    (env, stack)
  | Unreachable -> Ok (env, [ any ])
  | Select t ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    begin match t with
    | None ->
      begin match stack with
      | (Ref_type _ | Bot_ref) :: _tl -> Error (`Type_mismatch "select implicit")
      | Any :: _ -> Ok (env, [ Something; Any ])
      | hd :: Any :: _ -> Ok (env, hd :: [ Any ])
      | hd :: hd' :: tl ->
        let* b = Stack.match_types env.modul ~expected:hd ~got:hd' in
        if b then Ok (env, hd :: tl) else Error (`Type_mismatch "select")
      | _ -> Error (`Type_mismatch "select")
      end
    | Some ([] | _ :: _ :: _) -> Error `Invalid_result_arity
    | Some t ->
      let* () = list_iter (check_val_type env.modul) t in
      let t = List.map typ_of_val_type t in
      let* stack = Stack.pop env.modul t stack in
      let* stack = Stack.pop env.modul t stack in
      let+ stack = Stack.push t stack in
      (env, stack)
    end
  | I31 i -> typecheck_i31_instr env stack i
  | Struct i -> typecheck_struct_instr env stack i
  | Array i -> typecheck_array_instr env stack i
  | Any_convert_extern ->
    let* t, stack = Stack.pop_ref stack in
    let+ stack =
      match t with
      | Ref_type (null, ht) ->
        let* ok =
          Stack.match_heap_type ~subtype:true env.modul ~expected:Extern_ht
            ~got:ht
        in
        if ok then Stack.push [ Ref_type (null, Any_ht) ] stack
        else Error (`Type_mismatch "any.convert_extern: expected extern ref")
      | Bot_ref | Any | Something ->
        Stack.push [ Ref_type (No_null, Any_ht) ] stack
      | Num_type _ ->
        Error (`Type_mismatch "any.convert_extern: expected a ref type")
    in
    (env, stack)
  | Extern_convert_any ->
    let* t, stack = Stack.pop_ref stack in
    let+ stack =
      match t with
      | Ref_type (null, ht) ->
        let* ok =
          Stack.match_heap_type ~subtype:true env.modul ~expected:Any_ht ~got:ht
        in
        if ok then Stack.push [ Ref_type (null, Extern_ht) ] stack
        else Error (`Type_mismatch "extern.convert_any: expected any ref")
      | Bot_ref | Any | Something ->
        Stack.push [ Ref_type (No_null, Extern_ht) ] stack
      | Num_type _ ->
        Error (`Type_mismatch "extern.convert_any: expected a ref type")
    in
    (env, stack)

(* Checks that [label] accepts [sent], the values a catch clause branches with
   (top of stack first). *)
let check_catch env label sent msg =
  let* jt = Env.block_type_get label env in
  let* b = Stack.equal env.modul jt sent in
  if b then Ok () else Error (`Type_mismatch msg)

let rec typecheck_instr (env : Env.t) (stack : stack) (instr : instr Annotated.t)
  : (Env.t * stack) Result.t =
  Log.debug (fun m -> m "stack             : %a" Stack.pp stack);
  Log.debug (fun m ->
    m "typechecking instr: %a" (Binary.pp_instr ~short:true) instr.raw );
  match instr.raw with
  | Simple i -> typecheck_simple_instruction env stack i
  | Return ->
    let+ _stack =
      Stack.pop env.modul (List.rev_map typ_of_val_type env.result_type) stack
    in
    (env, [ any ])
  | If_else (_id, block_type, e1, e2) ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let* stack_e1 = typecheck_expr env e1 ~is_loop:false block_type ~stack in
    let+ _stack_e2 = typecheck_expr env e2 ~is_loop:false block_type ~stack in
    (env, stack_e1)
  | Block (_, bt, expr) ->
    let+ stack = typecheck_expr env expr ~is_loop:false bt ~stack in
    (env, stack)
  | Loop (_, bt, expr) ->
    let+ stack = typecheck_expr env expr ~is_loop:true bt ~stack in
    (env, stack)
  | Try_table (_, bt, catches, expr) ->
    let tag_payload tag =
      let+ _, (pt, _) = Env.tag_get tag env.modul in
      List.rev_map typ_of_pt pt
    in
    let* () =
      list_iter
        (function
          | Catch (tag, label) ->
            let* payload = tag_payload tag in
            check_catch env label payload "try_table catch"
          | Catch_ref (tag, label) ->
            let* payload = tag_payload tag in
            check_catch env label (ref_exn :: payload) "try_table catch_ref"
          | Catch_all label -> check_catch env label [] "try_table catch_all"
          | Catch_all_ref label ->
            check_catch env label [ ref_exn ] "try_table catch_all_ref" )
        catches
    in
    let+ stack = typecheck_expr env expr ~is_loop:false bt ~stack in
    (env, stack)
  | Throw tag ->
    let* _, (pt, _) = Env.tag_get tag env.modul in
    let+ _stack = Stack.pop env.modul (List.rev_map typ_of_pt pt) stack in
    (env, [ any ])
  | Throw_ref ->
    let+ _stack = Stack.pop env.modul [ exnref ] stack in
    (env, [ any ])
  | Call_indirect (tbl_id, bt) ->
    let* _tbl_type = Env.table_type_get tbl_id env.modul in
    let* () =
      if is_func_type env.modul _tbl_type then Ok ()
      else Error (`Type_mismatch "call_indirect")
    in
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let+ stack = Stack.pop_push env.modul bt stack in
    (env, stack)
  | Call i ->
    let* pt, rt = Env.func_get i env.modul in
    let* stack = Stack.pop env.modul (List.rev_map typ_of_pt pt) stack in
    let+ stack = Stack.push (List.rev_map typ_of_val_type rt) stack in
    (env, stack)
  | Call_ref t ->
    let* stack = Stack.pop env.modul [ Ref_type (Null, TypeUse t) ] stack in
    let* pt, rt = Env.type_get t env.modul in
    let* stack = Stack.pop env.modul (List.rev_map typ_of_pt pt) stack in
    let+ stack = Stack.push (List.rev_map typ_of_val_type rt) stack in
    (env, stack)
  | Return_call i ->
    let* pt, rt = Env.func_get i env.modul in
    let* b =
      Stack.equal env.modul
        (List.rev_map typ_of_val_type env.result_type)
        (List.rev_map typ_of_val_type rt)
    in
    if not b then Error (`Type_mismatch "return_call")
    else
      let+ _stack = Stack.pop env.modul (List.rev_map typ_of_pt pt) stack in
      (env, [ any ])
  | Return_call_indirect (tbl_id, (_, (pt, rt))) ->
    let* _tbl_type = Env.table_type_get tbl_id env.modul in
    let* () =
      if is_func_type env.modul _tbl_type then Ok ()
      else Error (`Type_mismatch "call_indirect")
    in
    let* b =
      Stack.equal env.modul
        (List.rev_map typ_of_val_type env.result_type)
        (List.rev_map typ_of_val_type rt)
    in
    if not b then Error (`Type_mismatch "return_call_indirect")
    else
      let* stack = Stack.pop env.modul [ i32 ] stack in
      let+ _stack = Stack.pop env.modul (List.rev_map typ_of_pt pt) stack in
      (env, [ any ])
  | Return_call_ref (t_opt, (pt, rt)) ->
    let* b =
      (* TODO: rename to "is_subtype" since its checks subtyping not just
         equality *)
      Stack.equal env.modul
        (List.rev_map typ_of_val_type env.result_type)
        (List.rev_map typ_of_val_type rt)
    in
    if not b then Error (`Type_mismatch "return_call_ref")
    else
      let ref_type =
        match t_opt with
        | Some t -> Ref_type (Null, TypeUse t)
        | None -> Ref_type (Null, Func_ht)
      in
      let* stack = Stack.pop env.modul [ ref_type ] stack in
      let+ _stack = Stack.pop env.modul (List.rev_map typ_of_pt pt) stack in
      (env, [ any ])
  | Br i ->
    let* jt = Env.block_type_get i env in
    let+ _stack = Stack.pop env.modul jt stack in
    (env, [ any ])
  | Br_if i ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let* jt = Env.block_type_get i env in
    let* stack = Stack.pop env.modul jt stack in
    let+ stack = Stack.push jt stack in
    (env, stack)
  | Br_table (branches, i) ->
    let* stack = Stack.pop env.modul [ i32 ] stack in
    let* default_jt = Env.block_type_get i env in
    let* _stack = Stack.pop env.modul default_jt stack in
    let+ () =
      array_iter
        (fun (i : indice) ->
          let* jt = Env.block_type_get i env in
          if not (List.length jt = List.length default_jt) then
            Error (`Type_mismatch "br_table")
          else
            let* _stack = Stack.pop env.modul jt stack in
            Ok () )
        branches
    in
    (env, [ any ])
  | Br_on_null i ->
    let* t, stack = Stack.pop_ref stack in
    let* jt = Env.block_type_get i env in
    (* The values under the reference get the label's types. *)
    let* stack = Stack.pop env.modul jt stack in
    let* stack = Stack.push jt stack in
    let* t = ref_type_as_non_null t in
    let+ stack = Stack.push [ t ] stack in
    (env, stack)
  | Br_on_non_null i ->
    let* t, stack = Stack.pop_ref stack in
    let* t = ref_type_as_non_null t in
    let* jt = Env.block_type_get i env in
    let* check_stack = Stack.push [ t ] stack in
    let* stack = Stack.pop env.modul jt check_stack in
    let+ stack =
      match jt with
      | _ :: prefix -> Stack.push prefix stack
      | [] -> Error (`Type_mismatch "br_on_non_null")
    in
    (env, stack)
  | Br_on_cast (id, rt1, rt2) ->
    let* is_sub =
      Stack.match_ref_type ~subtype:true env.modul ~expected:rt1 ~got:rt2
    in
    if not is_sub then
      Error (`Type_mismatch "br_on_cast: rt2 is not a subtype of rt1")
    else
      (* pop rt1 *)
      let* stack = Stack.pop env.modul [ Ref_type rt1 ] stack in
      (* check rt2 <= rt *)
      let* rt = Env.block_type_get id env in
      let* check_stack = Stack.push [ Ref_type rt2 ] stack in
      let* _ = Stack.pop env.modul rt check_stack in
      let* stack =
        match rt with
        | _ :: rt_prefix ->
          let* stack = Stack.pop env.modul rt_prefix stack in
          Stack.push rt_prefix stack
        | [] -> Error (`Type_mismatch "br_on_cast")
      in
      (* push rt_diff (rt1 \ rt2) *)
      let rt_diff = ref_type_diff rt1 rt2 in
      let+ stack = Stack.push [ Ref_type rt_diff ] stack in
      (env, stack)
  | Br_on_cast_fail (id, rt1, rt2) ->
    let* is_sub =
      Stack.match_ref_type ~subtype:true env.modul ~expected:rt1 ~got:rt2
    in
    if not is_sub then
      Error (`Type_mismatch "br_on_cast_fail: rt2 is not a subtype of rt1")
    else
      (* pop rt1 *)
      let* stack = Stack.pop env.modul [ Ref_type rt1 ] stack in
      (* check rt_diff (rt1 \ rt2) <= rt *)
      let* rt = Env.block_type_get id env in
      let rt_diff = ref_type_diff rt1 rt2 in
      let* check_stack = Stack.push [ Ref_type rt_diff ] stack in
      let* _ = Stack.pop env.modul rt check_stack in
      let* stack =
        match rt with
        | _ :: prefix ->
          let* stack = Stack.pop env.modul prefix stack in
          Stack.push prefix stack
        | [] -> Error (`Type_mismatch "br_on_cast_fail")
      in
      (* push rt2 *)
      let+ stack = Stack.push [ Ref_type rt2 ] stack in
      (env, stack)

and typecheck_expr env expr ~is_loop (block_type : block_type option)
  ~stack:previous_stack : stack Result.t =
  let pt, rt =
    Option.fold ~none:([], [])
      ~some:(fun ((_, (pt, rt)) : block_type) ->
        (List.rev_map typ_of_pt pt, List.rev_map typ_of_val_type rt) )
      block_type
  in
  let jump_type = if is_loop then pt else rt in
  let env = { env with blocks = jump_type :: env.blocks } in
  let* env, stack =
    list_fold_left
      (fun (env, stack) -> typecheck_instr env stack)
      (env, pt) expr.raw
  in
  let* b = Stack.equal env.modul rt stack in
  if not b then
    Error
      (`Type_mismatch
         (Fmt.str "expected a prefix of %a but stack has type %a" Stack.pp rt
            Stack.pp stack ) )
  else
    let* res = Stack.match_prefix env.modul ~prefix:pt ~stack:previous_stack in
    match res with
    | None ->
      Error
        (`Type_mismatch
           (Fmt.str "expected a prefix of %a but stack has type %a" Stack.pp pt
              Stack.pp previous_stack ) )
    | Some stack_to_push -> Stack.push rt stack_to_push

let typecheck_function (modul : Module.t) func refs =
  match func with
  | Origin.Imported _ -> Ok ()
  | Local (func : Func.t) ->
    let _, (params, result) = func.type_f in
    let* () = list_iter (fun (_, t) -> check_val_type modul t) func.locals in
    let env =
      Env.make ~params ~modul ~locals:func.locals ~result_type:result ~refs
    in
    let* stack =
      typecheck_expr env func.body ~is_loop:false
        (Some (None, ([], result)))
        ~stack:[]
    in
    let required = List.rev_map typ_of_val_type result in
    let* b = Stack.equal modul required stack in
    if not b then Error (`Type_mismatch "typecheck_function") else Ok ()

let typecheck_simple_const_instruction ?known_globals ~is_init
  (modul : Module.t) refs stack = function
  | I32 (Const _) -> Stack.push [ i32 ] stack
  | I64 (Const _) -> Stack.push [ i64 ] stack
  | F32 (Const _) -> Stack.push [ f32 ] stack
  | F64 (Const _) -> Stack.push [ f64 ] stack
  | V128 (Const _) -> Stack.push [ v128 ] stack
  | Ref (Null t) ->
    let* () = check_heap_type modul t in
    Stack.push [ Ref_type (Null, t) ] stack
  | Ref (Func i) ->
    if i >= Array.length modul.func then Error (`Unknown_func (Text.Raw i))
    else
      let resty =
        match modul.func.(i) with
        | Origin.Local { Func.type_f = Some idx, _; _ }
        | Imported { typ = Some idx, _; _ } ->
          TypeUse idx
        | _ -> Func_ht
      in
      Hashtbl.add refs i ();
      Stack.push [ Ref_type (No_null, resty) ] stack
  | Global (Get i) ->
    if
      Option.fold ~none:false ~some:(fun n -> i >= n) known_globals
      || i >= Array.length modul.global
    then Error (`Unknown_global (Text.Raw i))
    else
      let* mut, typ =
        match modul.global.(i) with
        | Origin.Local _ when is_init -> Error (`Unknown_global (Text.Raw i))
        | Local { typ; _ } | Imported { typ; _ } -> Ok typ
      in
      let* () =
        match mut with
        | Const -> Ok ()
        | Var -> Error `Constant_expression_required
      in
      Stack.push [ typ_of_val_type typ ] stack
  | I32 (Add | Mul | Sub) ->
    let* stack = Stack.pop modul [ i32; i32 ] stack in
    Stack.push [ i32 ] stack
  | I64 (Add | Mul | Sub) ->
    let* stack = Stack.pop modul [ i64; i64 ] stack in
    Stack.push [ i64 ] stack
  | I31 Ref ->
    let* stack = Stack.pop modul [ i32 ] stack in
    Stack.push [ Ref_type (No_null, I31_ht) ] stack
  | Extern_convert_any ->
    let null =
      match stack with Ref_type (No_null, _) :: _ -> Text.No_null | _ -> Null
    in
    let* stack = Stack.pop modul [ Ref_type (Null, Any_ht) ] stack in
    Stack.push [ Ref_type (null, Extern_ht) ] stack
  | Any_convert_extern ->
    let null =
      match stack with Ref_type (No_null, _) :: _ -> Text.No_null | _ -> Null
    in
    let* stack = Stack.pop modul [ Ref_type (Null, Extern_ht) ] stack in
    Stack.push [ Ref_type (null, Any_ht) ] stack
  | Array (New id) ->
    let* _mut, st = Env.type_get_array id modul in
    let elem_ty = unpack_storage_type st in
    let* stack = Stack.pop modul [ i32; elem_ty ] stack in
    Stack.push [ Ref_type (No_null, TypeUse id) ] stack
  | Array (New_default id) ->
    let* _mut, st = Env.type_get_array id modul in
    let* () =
      if is_defaultable st then Ok ()
      else
        Error
          (`Type_mismatch "array.new_default: element type must be defaultable")
    in
    let* stack = Stack.pop modul [ i32 ] stack in
    Stack.push [ Ref_type (No_null, TypeUse id) ] stack
  | Struct (New_default id) ->
    let* fields = Env.type_get_struct id modul in
    let* () =
      if List.for_all (fun (_, (_, st)) -> is_defaultable st) fields then Ok ()
      else
        Error
          (`Type_mismatch
             "struct.new_default: all field types must be defaultable" )
    in
    Stack.push [ Ref_type (No_null, TypeUse id) ] stack
  | Array (New_fixed (id, n)) ->
    let* _, st = Env.type_get_array id modul in
    let elem_ty = unpack_storage_type st in
    let n = Int32.to_int n in
    let* stack = Stack.pop modul (List.init n (fun _ -> elem_ty)) stack in
    Stack.push [ Ref_type (No_null, TypeUse id) ] stack
  | Struct (New id) ->
    let* fields = Env.type_get_struct id modul in
    let field_typs =
      List.rev_map (fun (_, (_, st)) -> unpack_storage_type st) fields
    in
    let* stack = Stack.pop modul field_typs stack in
    Stack.push [ Ref_type (No_null, TypeUse id) ] stack
  | _ -> Error `Constant_expression_required

let typecheck_const_instr ?known_globals ~is_init (modul : Module.t) refs stack
  instr =
  match instr.Annotated.raw with
  | Simple i ->
    typecheck_simple_const_instruction ?known_globals ~is_init modul refs stack
      i
  | _ -> Error `Constant_expression_required

let typecheck_const_expr ?known_globals ?(is_init = false) (modul : Module.t)
  refs expr =
  list_fold_left
    (typecheck_const_instr ?known_globals ~is_init modul refs)
    [] expr.Annotated.raw

let typecheck_global (modul : Module.t) refs known_globals
  (global : (Global.t, Global.Type.t) Origin.t) =
  match global with
  | Imported { typ; _ } -> check_val_type modul (snd typ)
  | Local { typ; init; _ } -> (
    let* () = check_val_type modul (snd typ) in
    let* real_type = typecheck_const_expr ~known_globals modul refs init in
    match real_type with
    | [ real_type ] ->
      let expected = typ_of_val_type @@ snd typ in
      let* b = typ_equal modul ~expected ~got:real_type in
      if b then Ok () else Error (`Type_mismatch "typecheck global 1")
    | _whatever -> Error (`Type_mismatch "typecheck_global 2") )

let typecheck_elem modul refs (elem : Elem.t) =
  let elem_null, elem_ty = elem.typ in
  let* () = check_heap_type modul elem_ty in
  let* () =
    list_iter
      (fun init ->
        let* real_type = typecheck_const_expr modul refs init in
        match real_type with
        | [ real_type ] ->
          let expected_type = Ref_type (elem_null, elem_ty) in
          let* b = typ_equal modul ~expected:expected_type ~got:real_type in
          if not b then
            Error
              (`Type_mismatch
                 (Fmt.str "expected %a got %a" pp_typ expected_type pp_typ
                    real_type ) )
          else Ok ()
        | _whatever -> Error (`Type_mismatch "typecheck elem 2") )
      elem.init
  in
  match elem.mode with
  | Passive | Declarative -> Ok ()
  | Active (tbl_i, offset) -> (
    let* tbl_null, tbl_ty = Env.table_type_get tbl_i modul in
    if
      (elem.explicit_typ && Text.compare_nullable tbl_null elem_null > 0)
      || not (is_subtype_heap_type elem_ty tbl_ty)
    then Error (`Type_mismatch "typecheck elem 3")
    else
      let* offset = typecheck_const_expr modul refs offset in
      match offset with
      | [ Num_type I32 ] -> Ok ()
      | _whatever -> Error (`Type_mismatch "typecheck_elem 5") )

let typecheck_data modul refs (data : Data.t) =
  match data.mode with
  | Passive -> Ok ()
  | Active (n, e) -> (
    let* _ = check_mem modul n in
    let* t = typecheck_const_expr modul refs e in
    match t with
    | [ Num_type I32 ] -> Ok ()
    | _whatever -> Error (`Type_mismatch "typecheck_data") )

let typecheck_start { start; func; _ } =
  match start with
  | None -> Ok ()
  | Some idx -> (
    let* f =
      if idx >= Array.length func then Error (`Unknown_func (Text.Raw idx))
      else Ok func.(idx)
    in
    match f with
    | Local { type_f = _, ([], []); _ } | Imported { typ = _, ([], []); _ } ->
      Ok ()
    | _ -> Error `Start_function )

let validate_exports modul =
  let* () =
    array_iter
      (fun { Export.id; name = _ } ->
        let* _t = Env.func_get id modul in
        Ok () )
      modul.exports.func
  in
  let* () =
    array_iter
      (fun { Export.id; name = _ } ->
        let* _t = Env.table_type_get id modul in
        Ok () )
      modul.exports.table
  in
  let* () =
    array_iter
      (fun { Export.id; name = _ } ->
        let* _t = Env.global_get id modul in
        Ok () )
      modul.exports.global
  in
  let* () =
    array_iter
      (fun { Export.id; name = _ } ->
        let* _t = Env.tag_get id modul in
        Ok () )
      modul.exports.tag
  in
  array_iter
    (fun { id; Export.name = _ } ->
      let* _ = check_mem modul id in
      Ok () )
    modul.exports.mem

let validate_table_limits : Binary.Table.Type.limits -> unit Result.t = function
  | I32 { min; max = Some max } when Int32.lt_u max min ->
    Error `Size_minimum_greater_than_maximum
  | I64 { min; max = Some max } when Int64.lt_u max min ->
    Error `Size_minimum_greater_than_maximum
  | _ -> Ok ()

let validate_table_init modul refs id init ((nullable, _) as rt) =
  match init with
  | None ->
    begin match nullable with
    | (Null : Text.nullable) -> Ok ()
    | No_null ->
      let has_init_elem =
        Array.exists
          (fun e ->
            match e with
            | Elem.{ mode = Active (id', _); _ } when id = id' -> true
            | _ -> false )
          modul.elem
      in
      if has_init_elem then Ok ()
      else
        Error
          (`Type_mismatch
             (Fmt.str
                "Table type is %a but init was not provided and is not nullable"
                pp_ref_type rt ) )
    end
  | Some init ->
    let* res_tys = typecheck_const_expr ~is_init:true modul refs init in
    begin match res_tys with
    | [ Ref_type got ] ->
      let* res = Stack.match_ref_type ~subtype:true ~expected:rt ~got modul in
      if res then Ok ()
      else
        Error
          (`Type_mismatch
             (Fmt.str "Table type is %a but init expr is of type %a" pp_ref_type
                rt pp_typ_list res_tys ) )
    | _ ->
      Error
        (`Type_mismatch
           (Fmt.str "Table type is %a but init expr is of type %a" pp_ref_type
              rt pp_typ_list res_tys ) )
    end

let validate_table_ref_type (modul : Module.t) : ref_type -> unit Result.t =
  function
  | _, TypeUse i when i >= Array.length modul.types ->
    Error (`Unknown_type (Text.Raw i))
  | _ -> Ok ()

let validate_table modul refs id t =
  match t with
  | Origin.Local Table.{ typ = limits, rt; init; _ } ->
    let* () = validate_table_ref_type modul rt in
    let* () = validate_table_init modul refs id init rt in
    validate_table_limits limits
  | Imported { typ = limits, rt; _ } ->
    let* () = validate_table_ref_type modul rt in
    validate_table_limits limits

let validate_tables modul refs =
  array_iteri (validate_table modul refs) modul.table

let validate_memory_limit : Binary.Mem.Type.limits -> unit Result.t = function
  | I32 { min; max } ->
    begin match max with
    | None ->
      if Int32.lt_u 0x1_0000l min then Error `Memory_size_too_large else Ok ()
    | Some max ->
      if Int32.lt_u max min then Error `Size_minimum_greater_than_maximum
      else if Int32.lt_u 0x1_0000l min || Int32.lt_u 0x1_0000l max then
        Error `Memory_size_too_large
      else Ok ()
    end
  | I64 { min; max } ->
    begin match max with
    | None ->
      if min > 0x1_0000_0000_0000 then Error `Memory_size_too_large else Ok ()
    | Some max ->
      if min > max then Error `Size_minimum_greater_than_maximum
      else if min > 0x1_0000_0000_0000 || max > 0x1_0000_0000_0000 then
        Error `Memory_size_too_large
      else Ok ()
    end

let validate_mem modul =
  array_iter
    (function
      | Origin.Local (_, typ) | Imported { typ; _ } -> validate_memory_limit typ )
    modul.mem

let validate_value_type (modul : Module.t) = function
  | Binary.Ref_type (_, TypeUse i) when i >= Array.length modul.types ->
    Error (`Unknown_type (Text.Raw i))
  | Ref_type _ | Num_type _ -> Ok ()

let validate_storage_type (modul : Module.t) = function
  | Val_type vt -> validate_value_type modul vt
  | Pack_type _ -> Ok ()

let is_sub_heap_type_mod (modul : Module.t) ha hb =
  Binary.is_subtype_heap_type ha hb
  ||
  match (ha, hb) with
  | TypeUse i, TypeUse j ->
    let types = modul.types
    and tg = modul_type_groups modul in
    Binary.is_subtype types tg types tg ~got:i ~expected:j
  | TypeUse i, _ when i < Array.length modul.types ->
    let abstract =
      match modul.types.(i).ct with
      | Def_func_t _ -> Func_ht
      | Def_struct_t _ -> Struct_ht
      | Def_array_t _ -> Array_ht
    in
    Binary.is_subtype_heap_type abstract hb
  | _ -> false

let is_sub_storage_type_mod modul sa sb =
  match (sa, sb) with
  | Pack_type I8, Pack_type I8 | Pack_type I16, Pack_type I16 -> true
  | Val_type (Num_type na), Val_type (Num_type nb) -> Text.num_type_eq na nb
  | Val_type (Ref_type (na, ha)), Val_type (Ref_type (nb, hb)) ->
    ( match (na, nb) with
      | Null, Null | No_null, No_null | No_null, Null -> true
      | _ -> false )
    && is_sub_heap_type_mod modul ha hb
  | _ -> false

let storage_type_eq_mod sa sb =
  match (sa, sb) with
  | Pack_type I8, Pack_type I8 | Pack_type I16, Pack_type I16 -> true
  | Val_type va, Val_type vb -> val_type_eq va vb
  | _ -> false

let check_field_depth modul (m_sub, st_sub) (m_super, st_super) =
  if not (Bool.equal (Text.is_mut m_sub) (Text.is_mut m_super)) then false
  else if Text.is_mut m_sub then storage_type_eq_mod st_sub st_super
  else is_sub_storage_type_mod modul st_sub st_super

let rec list_take n lst =
  if n = 0 then []
  else match lst with [] -> [] | x :: xs -> x :: list_take (n - 1) xs

let check_comp_type_depth modul ct_sub ct_super =
  match (ct_sub, ct_super) with
  | Def_func_t (ps_sub, rs_sub), Def_func_t (ps_super, rs_super) ->
    List.length ps_sub = List.length ps_super
    && List.length rs_sub = List.length rs_super
    && List.for_all2
         (fun (_, vt_sub) (_, vt_super) ->
           is_sub_storage_type_mod modul (Val_type vt_super) (Val_type vt_sub) )
         ps_sub ps_super
    && List.for_all2
         (fun vt_sub vt_super ->
           is_sub_storage_type_mod modul (Val_type vt_sub) (Val_type vt_super) )
         rs_sub rs_super
  | Def_struct_t fl_sub, Def_struct_t fl_super ->
    List.length fl_sub >= List.length fl_super
    && List.for_all2
         (fun (_, ft_sub) (_, ft_super) ->
           check_field_depth modul ft_sub ft_super )
         (list_take (List.length fl_super) fl_sub)
         fl_super
  | Def_array_t ft_sub, Def_array_t ft_super ->
    check_field_depth modul ft_sub ft_super
  | _ -> false

(* Supertype indices are checked for every type before any subtyping check,
   as the latter may look at a type whose supertype is invalid. *)
let check_super_type_ids (modul : Module.t) ~self (st : sub_type) =
  if List.length st.ids > 1 then Error (`Msg "multiple supertypes")
  else
    list_iter
      (fun super_id ->
        if super_id >= Array.length modul.types then
          Error (`Unknown_type (Text.Raw super_id))
        else if super_id >= self then
          (* a supertype must be defined before, even in the same rec group *)
          Error (`Msg "forward use of type")
        else Ok () )
      st.ids

let check_sub_type_decl (modul : Module.t) (st : sub_type) =
  list_iter
    (fun super_id ->
      let super_st = modul.types.(super_id) in
      if super_st.final then Error (`Msg "sub type")
      else if not (check_comp_type_depth modul st.ct super_st.ct) then
        Error (`Msg "sub type")
      else Ok () )
    st.ids

let validate_type_defs (modul : Module.t) =
  let* () =
    array_iteri (fun self st -> check_super_type_ids modul ~self st) modul.types
  in
  array_iter
    (fun ({ ct; _ } as st : sub_type) ->
      let* () = check_sub_type_decl modul st in
      match ct with
      | Def_func_t (params, results) ->
        let* () =
          list_iter (fun (_, vt) -> validate_value_type modul vt) params
        in
        list_iter (validate_value_type modul) results
      | Def_struct_t fields ->
        list_iter (fun (_, (_, st)) -> validate_storage_type modul st) fields
      | Def_array_t (_, st) -> validate_storage_type modul st )
    modul.types

let validate_tags (modul : Module.t) =
  array_iter
    (fun (tag : (Tag.t, block_type) Origin.t) ->
      let _, (_, rt) =
        match tag with Local { typ; _ } -> typ | Imported { typ; _ } -> typ
      in
      if List.is_empty rt then Ok ()
      else Error (`Type_mismatch "non-empty tag result type") )
    modul.tag

let modul (modul : Module.t) =
  Log.info (fun m -> m "typechecking ...");
  Log.bench_fn "typechecking time" @@ fun () ->
  let refs = Hashtbl.create 512 in
  let* () = validate_type_defs modul in
  let* () = array_iteri (typecheck_global modul refs) modul.global in
  let* () = array_iter (typecheck_elem modul refs) modul.elem in
  let* () = array_iter (typecheck_data modul refs) modul.data in
  let* () = typecheck_start modul in
  let* () = validate_exports modul in
  let* () = validate_tags modul in
  let* () = validate_tables modul refs in
  let* () = validate_mem modul in
  Array.iter
    (fun (export : Export.t) -> Hashtbl.add refs export.id ())
    modul.exports.func;
  array_iter (fun func -> typecheck_function modul func refs) modul.func
