(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

let convert_indice : Binary.indice -> Text.indice = function i -> Text.Raw i

let convert_heap_type : Binary.heap_type -> Text.heap_type = function
  | TypeUse id -> TypeUse (Raw id)
  | Any_ht -> Any_ht
  | Eq_ht -> Eq_ht
  | I31_ht -> I31_ht
  | Struct_ht -> Struct_ht
  | Array_ht -> Array_ht
  | None_ht -> None_ht
  | Func_ht -> Func_ht
  | NoFunc_ht -> NoFunc_ht
  | Exn_ht -> Exn_ht
  | NoExn_ht -> NoExn_ht
  | Extern_ht -> Extern_ht
  | NoExtern_ht -> NoExtern_ht

let convert_ref_type ((n, ht) : Binary.ref_type) : Text.ref_type =
  (n, convert_heap_type ht)

let convert_val_type : Binary.val_type -> Text.val_type = function
  | Num_type nt -> Num_type nt
  | Ref_type rt -> Ref_type (convert_ref_type rt)

let convert_func_type ((pt, rt) : Binary.func_type) : Text.func_type =
  ( List.map (fun (id, vt) -> (id, convert_val_type vt)) pt
  , List.map convert_val_type rt )

let convert_block_type : Binary.block_type -> Text.block_type = function
  | opt, ft ->
    let opt = Option.map convert_indice opt in
    Text.Bt_raw (opt, convert_func_type ft)

let convert_memarg ({ offset; align } : Binary.memarg) : Text.memarg =
  let offset =
    if Int64.lt 0L offset then Some (Int64.to_string_u offset) else None
  in
  let align =
    assert (Int32.le 0l align);
    Some (Int32.to_string_u (Int32.shl 1l align))
  in
  { offset; align }

let convert_i32_instr : Binary.i32_instr -> Text.i32_instr = function
  | (Binary.Const i : Binary.i32_instr) -> Const i
  | Clz -> Clz
  | Ctz -> Ctz
  | Popcnt -> Popcnt
  | Add -> Add
  | Sub -> Sub
  | Mul -> Mul
  | Div_s -> Div_s
  | Div_u -> Div_u
  | Rem_s -> Rem_s
  | Rem_u -> Rem_u
  | And -> And
  | Or -> Or
  | Xor -> Xor
  | Shl -> Shl
  | Shr_s -> Shr_s
  | Shr_u -> Shr_u
  | Rotl -> Rotl
  | Rotr -> Rotr
  | Eqz -> Eqz
  | Eq -> Eq
  | Ne -> Ne
  | Lt_s -> Lt_s
  | Lt_u -> Lt_u
  | Gt_s -> Gt_s
  | Gt_u -> Gt_u
  | Le_s -> Le_s
  | Le_u -> Le_u
  | Ge_s -> Ge_s
  | Ge_u -> Ge_u
  | Extend8_s -> Extend8_s
  | Extend16_s -> Extend16_s
  | Wrap_i64 -> Wrap_i64
  | Trunc_f_s nn -> Trunc_f_s nn
  | Trunc_f_u nn -> Trunc_f_u nn
  | Trunc_sat_f_s nn -> Trunc_sat_f_s nn
  | Trunc_sat_f_u nn -> Trunc_sat_f_u nn
  | Reinterpret_f nn -> Reinterpret_f nn
  | Load (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load (indice, memarg)
  | Load8_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8_s (indice, memarg)
  | Load8_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8_u (indice, memarg)
  | Load16_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16_s (indice, memarg)
  | Load16_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16_u (indice, memarg)
  | Store (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store (indice, memarg)
  | Store8 (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store8 (indice, memarg)
  | Store16 (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store16 (indice, memarg)

let convert_i64_instr : Binary.i64_instr -> Text.i64_instr = function
  | Const i -> Const i
  | Clz -> Clz
  | Ctz -> Ctz
  | Popcnt -> Popcnt
  | Add -> Add
  | Sub -> Sub
  | Mul -> Mul
  | Div_s -> Div_s
  | Div_u -> Div_u
  | Rem_s -> Rem_s
  | Rem_u -> Rem_u
  | And -> And
  | Or -> Or
  | Xor -> Xor
  | Shl -> Shl
  | Shr_s -> Shr_s
  | Shr_u -> Shr_u
  | Rotl -> Rotl
  | Rotr -> Rotr
  | Eqz -> Eqz
  | Eq -> Eq
  | Ne -> Ne
  | Lt_s -> Lt_s
  | Lt_u -> Lt_u
  | Gt_s -> Gt_s
  | Gt_u -> Gt_u
  | Le_s -> Le_s
  | Le_u -> Le_u
  | Ge_s -> Ge_s
  | Ge_u -> Ge_u
  | Extend8_s -> Extend8_s
  | Extend16_s -> Extend16_s
  | Extend32_s -> Extend32_s
  | Extend_i32_s -> Extend_i32_s
  | Extend_i32_u -> Extend_i32_u
  | Trunc_f_s nn -> Trunc_f_s nn
  | Trunc_f_u nn -> Trunc_f_u nn
  | Trunc_sat_f_s nn -> Trunc_sat_f_s nn
  | Trunc_sat_f_u nn -> Trunc_sat_f_u nn
  | Reinterpret_f nn -> Reinterpret_f nn
  | Load (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load (indice, memarg)
  | Load8_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8_s (indice, memarg)
  | Load8_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8_u (indice, memarg)
  | Load16_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16_s (indice, memarg)
  | Load16_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16_u (indice, memarg)
  | Load32_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load32_s (indice, memarg)
  | Load32_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load32_u (indice, memarg)
  | Store (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store (indice, memarg)
  | Store8 (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store8 (indice, memarg)
  | Store16 (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store16 (indice, memarg)
  | Store32 (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store32 (indice, memarg)

let convert_f32_instr : Binary.f32_instr -> Text.f32_instr = function
  | (Const f : Binary.f32_instr) -> Const f
  | Abs -> Abs
  | Neg -> Neg
  | Sqrt -> Sqrt
  | Ceil -> Ceil
  | Floor -> Floor
  | Trunc -> Trunc
  | Nearest -> Nearest
  | Add -> Add
  | Sub -> Sub
  | Mul -> Mul
  | Div -> Div
  | Min -> Min
  | Max -> Max
  | Copysign -> Copysign
  | Eq -> Eq
  | Ne -> Ne
  | Lt -> Lt
  | Gt -> Gt
  | Le -> Le
  | Ge -> Ge
  | Demote_f64 -> Demote_f64
  | Convert_i_s nn -> Convert_i_s nn
  | Convert_i_u nn -> Convert_i_u nn
  | Reinterpret_i nn -> Reinterpret_i nn
  | Load (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load (indice, memarg)
  | Store (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store (indice, memarg)

let convert_f64_instr : Binary.f64_instr -> Text.f64_instr = function
  | (Const f : Binary.f64_instr) -> Const f
  | Abs -> Abs
  | Neg -> Neg
  | Sqrt -> Sqrt
  | Ceil -> Ceil
  | Floor -> Floor
  | Trunc -> Trunc
  | Nearest -> Nearest
  | Add -> Add
  | Sub -> Sub
  | Mul -> Mul
  | Div -> Div
  | Min -> Min
  | Max -> Max
  | Copysign -> Copysign
  | Eq -> Eq
  | Ne -> Ne
  | Lt -> Lt
  | Gt -> Gt
  | Le -> Le
  | Ge -> Ge
  | Promote_f32 -> Promote_f32
  | Convert_i_s nn -> Convert_i_s nn
  | Convert_i_u nn -> Convert_i_u nn
  | Reinterpret_i nn -> Reinterpret_i nn
  | Load (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load (indice, memarg)
  | Store (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store (indice, memarg)

let convert_v128_instr : Binary.v128_instr -> Text.v128_instr = function
  | Const n -> Const n
  | Not -> Not
  | And -> And
  | Or -> Or
  | Any_true -> Any_true
  | Load16x4_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16x4_s (indice, memarg)
  | Load16x4_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16x4_u (indice, memarg)
  | Load32_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load32_lane (indice, memarg, n)
  | Load64_zero (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load64_zero (indice, memarg)
  | Load (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load (indice, memarg)
  | Store (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store (indice, memarg)
  | Bitselect -> Bitselect
  | Xor -> Xor
  | Andnot -> Andnot
  | Load8_splat (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8_splat (indice, memarg)
  | Load8_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8_lane (indice, memarg, n)
  | Load8x8_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8x8_s (indice, memarg)
  | Load8x8_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load8x8_u (indice, memarg)
  | Load16_splat (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16_splat (indice, memarg)
  | Load16_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load16_lane (indice, memarg, n)
  | Load32_splat (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load32_splat (indice, memarg)
  | Load32_zero (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load32_zero (indice, memarg)
  | Load64_splat (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load64_splat (indice, memarg)
  | Load64_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load64_lane (indice, memarg, n)
  | Store8_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store8_lane (indice, memarg, n)
  | Store64_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store64_lane (indice, memarg, n)
  | Store32_zero (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store32_zero (indice, memarg)
  | Store32_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store32_lane (indice, memarg, n)
  | Store16_lane (indice, memarg, n) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Store16_lane (indice, memarg, n)
  | Load32x2_s (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load32x2_s (indice, memarg)
  | Load32x2_u (indice, memarg) ->
    let indice = convert_indice indice in
    let memarg = convert_memarg memarg in
    Load32x2_u (indice, memarg)

let convert_ref_instr : Binary.ref_instr -> Text.ref_instr = function
  | Null heap_type -> Null (convert_heap_type heap_type)
  | Is_null -> Is_null
  | As_non_null -> As_non_null
  | Func indice ->
    let indice = convert_indice indice in
    Func indice
  | Eq -> Eq
  | Test rt -> Test (convert_ref_type rt)
  | Cast rt -> Cast (convert_ref_type rt)

let convert_local_instr : Binary.local_instr -> Text.local_instr = function
  | Get indice ->
    let indice = convert_indice indice in
    Get indice
  | Set indice ->
    let indice = convert_indice indice in
    Set indice
  | Tee indice ->
    let indice = convert_indice indice in
    Tee indice

let convert_global_instr : Binary.global_instr -> Text.global_instr = function
  | Get indice ->
    let indice = convert_indice indice in
    Get indice
  | Set indice ->
    let indice = convert_indice indice in
    Set indice

let convert_table_instr : Binary.table_instr -> Text.table_instr = function
  | Get indice ->
    let indice = convert_indice indice in
    Get indice
  | Set indice ->
    let indice = convert_indice indice in
    Set indice
  | Size indice ->
    let indice = convert_indice indice in
    Size indice
  | Grow indice ->
    let indice = convert_indice indice in
    Grow indice
  | Fill indice ->
    let indice = convert_indice indice in
    Fill indice
  | Copy (indice1, indice2) ->
    let indice1 = convert_indice indice1 in
    let indice2 = convert_indice indice2 in
    Copy (indice1, indice2)
  | Init (indice1, indice2) ->
    let indice1 = convert_indice indice1 in
    let indice2 = convert_indice indice2 in
    Init (indice1, indice2)

let convert_elem_instr : Binary.elem_instr -> Text.elem_instr = function
  | Drop indice ->
    let indice = convert_indice indice in
    Drop indice

let convert_memory_instr : Binary.memory_instr -> Text.memory_instr = function
  | Size indice ->
    let indice = convert_indice indice in
    Size indice
  | Grow indice ->
    let indice = convert_indice indice in
    Grow indice
  | Fill indice ->
    let indice = convert_indice indice in
    Fill indice
  | Copy (indice1, indice2) ->
    let indice1 = convert_indice indice1 in
    let indice2 = convert_indice indice2 in
    Copy (indice1, indice2)
  | Init (indice1, indice2) ->
    let indice1 = convert_indice indice1 in
    let indice2 = convert_indice indice2 in
    Init (indice1, indice2)

let convert_data_instr : Binary.data_instr -> Text.data_instr = function
  | Drop indice ->
    let indice = convert_indice indice in
    Drop indice

let convert_struct_instr : Binary.struct_instr -> Text.struct_instr = function
  | New id -> New (convert_indice id)
  | New_default id -> New_default (convert_indice id)
  | Get (id1, id2) -> Get (convert_indice id1, convert_indice id2)
  | Get_s (id1, id2) -> Get_s (convert_indice id1, convert_indice id2)
  | Get_u (id1, id2) -> Get_u (convert_indice id1, convert_indice id2)
  | Set (id1, id2) -> Set (convert_indice id1, convert_indice id2)

let convert_array_instr : Binary.array_instr -> Text.array_instr = function
  | New id -> New (convert_indice id)
  | New_default id -> New_default (convert_indice id)
  | New_fixed (id, n) -> New_fixed (convert_indice id, n)
  | New_data (id1, id2) -> New_data (convert_indice id1, convert_indice id2)
  | New_elem (id1, id2) -> New_elem (convert_indice id1, convert_indice id2)
  | Get id -> Get (convert_indice id)
  | Get_s id -> Get_s (convert_indice id)
  | Get_u id -> Get_u (convert_indice id)
  | Set id -> Set (convert_indice id)
  | Len -> Len
  | Fill id -> Fill (convert_indice id)
  | Copy (id1, id2) -> Copy (convert_indice id1, convert_indice id2)
  | Init_data (id1, id2) -> Init_data (convert_indice id1, convert_indice id2)
  | Init_elem (id1, id2) -> Init_elem (convert_indice id1, convert_indice id2)

let convert_simple_instruction : Binary.simple_instruction -> Text.instr =
  function
  | Binary.I32 i -> Text.I32 (convert_i32_instr i)
  | I64 i -> Text.I64 (convert_i64_instr i)
  | F32 i -> Text.F32 (convert_f32_instr i)
  | F64 i -> Text.F64 (convert_f64_instr i)
  | V128 i -> Text.V128 (convert_v128_instr i)
  | I8x16 i -> Text.I8x16 i
  | I16x8 i -> Text.I16x8 i
  | I32x4 i -> Text.I32x4 i
  | I64x2 i -> Text.I64x2 i
  | F32x4 i -> Text.F32x4 i
  | F64x2 i -> Text.F64x2 i
  | Ref i -> Ref (convert_ref_instr i)
  | Local i -> Local (convert_local_instr i)
  | Global i -> Global (convert_global_instr i)
  | Table i -> Table (convert_table_instr i)
  | Elem i -> Elem (convert_elem_instr i)
  | Memory i -> Memory (convert_memory_instr i)
  | Data i -> Data (convert_data_instr i)
  | I31 i -> I31 i
  | Struct i -> Struct (convert_struct_instr i)
  | Array i -> Array (convert_array_instr i)
  | Select typ ->
    begin match typ with
    | None -> Select None
    | Some [ t ] -> Select (Some [ convert_val_type t ])
    | Some [] | Some (_ :: _ :: _) ->
      (* invalid result arity *)
      (* TODO: maybe we could change the type of Binary.Select to prevent this from happening? *)
      assert false
    end
  | Unreachable -> Unreachable
  | Drop -> Drop
  | Nop -> Nop
  | Any_convert_extern -> Any_convert_extern
  | Extern_convert_any -> Extern_convert_any

let rec convert_instr : Binary.instr -> Text.instr = function
  | Binary.Simple i -> convert_simple_instruction i
  | Return -> Return
  | Br_table (ids, id) ->
    let ids = Array.map convert_indice ids in
    let id = convert_indice id in
    Br_table (ids, id)
  | Br_if id ->
    let id = convert_indice id in
    Br_if id
  | Br id ->
    let id = convert_indice id in
    Br id
  | Br_on_null id ->
    let id = convert_indice id in
    Br_on_null id
  | Br_on_non_null id ->
    let id = convert_indice id in
    Br_on_non_null id
  | Br_on_cast (id, rt1, rt2) ->
    let id = convert_indice id in
    let rt1 = convert_ref_type rt1 in
    let rt2 = convert_ref_type rt2 in
    Br_on_cast (id, rt1, rt2)
  | Br_on_cast_fail (id, rt1, rt2) ->
    let id = convert_indice id in
    let rt1 = convert_ref_type rt1 in
    let rt2 = convert_ref_type rt2 in
    Br_on_cast_fail (id, rt1, rt2)
  | Call id ->
    let id = convert_indice id in
    Call id
  | Return_call id ->
    let id = convert_indice id in
    Return_call id
  | If_else (id, bt, e1, e2) ->
    let bt = Option.map convert_block_type bt in
    let e1 = convert_expr e1 in
    let e2 = convert_expr e2 in
    If_else (id, bt, e1, e2)
  | Loop (id, bt, e) ->
    let bt = Option.map convert_block_type bt in
    let e = convert_expr e in
    Loop (id, bt, e)
  | Block (id, bt, e) ->
    let bt = Option.map convert_block_type bt in
    let e = convert_expr e in
    Block (id, bt, e)
  | Try_table (id, bt, catches, e) ->
    let bt = Option.map convert_block_type bt in
    let catches =
      List.map
        (function
          | Binary.Catch (tag, label) ->
            Text.Catch (convert_indice tag, convert_indice label)
          | Catch_ref (tag, label) ->
            Text.Catch_ref (convert_indice tag, convert_indice label)
          | Catch_all label -> Catch_all (convert_indice label)
          | Catch_all_ref label -> Catch_all_ref (convert_indice label) )
        catches
    in
    let e = convert_expr e in
    Try_table (id, bt, catches, e)
  | Throw tag -> Throw (convert_indice tag)
  | Throw_ref -> Throw_ref
  | Call_indirect (tbl_i, bt) ->
    let tbl_i = convert_indice tbl_i in
    let bt = convert_block_type bt in
    Call_indirect (tbl_i, bt)
  | Return_call_indirect (tbl_i, bt) ->
    let tbl_i = convert_indice tbl_i in
    let bt = convert_block_type bt in
    Return_call_indirect (tbl_i, bt)
  | Call_ref t ->
    let t = convert_indice t in
    Call_ref t
  | Return_call_ref bt ->
    let bt = convert_block_type bt in
    Return_call_ref bt

and convert_expr (e : Binary.expr Annotated.t) : Text.expr =
  List.map (fun i -> convert_instr i.Annotated.raw) e.raw

let convert_elem_mode : Binary.Elem.Mode.t -> Text.Elem.Mode.t = function
  | Binary.Elem.Mode.Passive -> Text.Elem.Mode.Passive
  | Declarative -> Declarative
  | Active (i, e) ->
    let i = Some (Text.Raw i) in
    let e = convert_expr e in
    Active (i, e)

let convert_elem : Binary.Elem.t -> Text.Elem.t = function
  | { Binary.Elem.id; typ; init; mode; explicit_typ } ->
    let init = List.map convert_expr init in
    let mode = convert_elem_mode mode in
    { Text.Elem.id; typ = convert_ref_type typ; init; mode; explicit_typ }

let convert_data_mode : Binary.Data.Mode.t -> Text.Data.Mode.t = function
  | Binary.Data.Mode.Passive -> Text.Data.Mode.Passive
  | Active (i, e) ->
    let e = convert_expr e in
    Active (Some (Raw i), e)

let convert_data : Binary.Data.t -> Text.Data.t = function
  | { Binary.Data.id; init; mode } ->
    let mode = convert_data_mode mode in
    { Text.Data.id; init; mode }

let convert_storage_type : Binary.storage_type -> Text.storage_type = function
  | Val_type vt -> Val_type (convert_val_type vt)
  | Pack_type pt -> Pack_type pt

let convert_sub_type Binary.{ final; ids; ct } : Text.sub_type =
  let ids = List.map convert_indice ids in
  match ct with
  | Def_func_t ft -> { final; ids; ct = Def_func_t (convert_func_type ft) }
  | Def_array_t (mut, st) ->
    { final; ids; ct = Def_array_t (mut, convert_storage_type st) }
  | Def_struct_t fl ->
    { final
    ; ids
    ; ct =
        Def_struct_t
          (List.map
             (fun (id, (mut, st)) ->
               let id = Option.map convert_indice id in
               let st = convert_storage_type st in
               (id, (mut, st)) )
             fl )
    }

let from_type_defs type_defs : Text.Module.Field.t list =
  Array.map
    (fun (ty : Binary.Typedef.t) ->
      match ty with
      | SimpleType (id, ft) ->
        Text.Module.Field.Typedef (SimpleType (id, convert_sub_type ft))
      | RecType ftl ->
        Text.Module.Field.Typedef
          (RecType (List.map (fun (id, ft) -> (id, convert_sub_type ft)) ftl)) )
    type_defs
  |> Array.to_list

let from_global (global : (Binary.Global.t, Binary.Global.Type.t) Origin.t array)
  : Text.Module.Field.t list =
  Array.map
    (function
      | Origin.Local ({ typ = mut, vt; init; id } : Binary.Global.t) ->
        let init = convert_expr init in
        let typ = (mut, convert_val_type vt) in
        Text.Module.Field.Global { typ; init; id }
      | Imported { modul_name; name; assigned_name; typ = mut, vt } ->
        let typ =
          Text.Import.Type.Global (assigned_name, (mut, convert_val_type vt))
        in
        Text.Module.Field.Import { modul_name; name; typ } )
    global
  |> Array.to_list

let convert_table_limits : Binary.Table.Type.limits -> Text.limits = function
  | I64 { min; max } ->
    { is_i64 = true
    ; min = Int64.to_string_u min
    ; max = Option.map Int64.to_string_u max
    }
  | I32 { min; max } ->
    { is_i64 = false
    ; min = Int32.to_string_u min
    ; max = Option.map Int32.to_string_u max
    }

let from_table table : Text.Module.Field.t list =
  Array.map
    (function
      | Origin.Local Binary.Table.{ id; typ = limits, rt; init } ->
        let init = Option.map convert_expr init in
        Text.Module.Field.Table
          { id; typ = (convert_table_limits limits, convert_ref_type rt); init }
      | Imported { modul_name; name; assigned_name; typ = limits, rt } ->
        let typ =
          Text.Import.Type.Table
            (assigned_name, (convert_table_limits limits, convert_ref_type rt))
        in
        Import { modul_name; name; typ } )
    table
  |> Array.to_list

let convert_mem_limits : Binary.Mem.Type.limits -> Text.limits = function
  | I64 { min; max } ->
    { is_i64 = true
    ; min = Int.to_string min
    ; max = Option.map Int.to_string max
    }
  | I32 { min; max } ->
    { is_i64 = false
    ; min = Int32.to_string_u min
    ; max = Option.map Int32.to_string_u max
    }

let from_mem mem : Text.Module.Field.t list =
  Array.map
    (function
      | Origin.Local (name, t) ->
        Text.Module.Field.Mem (name, convert_mem_limits t)
      | Imported { modul_name; name; assigned_name; typ } ->
        let typ =
          Text.Import.Type.Mem (assigned_name, convert_mem_limits typ)
        in
        Import { modul_name; name; typ } )
    mem
  |> Array.to_list

let from_func func : Text.Module.Field.t list =
  Array.map
    (function
      | Origin.Local (func : Binary.Func.t) ->
        let type_f = convert_block_type func.type_f in
        let body = convert_expr func.body in
        let id = func.id in
        let locals =
          List.map (fun (id, vt) -> (id, convert_val_type vt)) func.locals
        in
        Text.Module.Field.Func { type_f; locals; body; id }
      | Imported { modul_name; name; assigned_name; typ } ->
        let typ = convert_block_type typ in
        let typ = Text.Import.Type.Func (assigned_name, typ) in
        Text.Module.Field.Import { modul_name; name; typ } )
    func
  |> Array.to_list

let from_tag tag : Text.Module.Field.t list =
  Array.map
    (function
      | Origin.Local ({ id; typ } : Binary.Tag.t) ->
        Text.Module.Field.Tag { id; typ = convert_block_type typ }
      | Imported { modul_name; name; assigned_name; typ } ->
        let typ =
          Text.Import.Type.Tag (assigned_name, convert_block_type typ)
        in
        Text.Module.Field.Import { modul_name; name; typ } )
    tag
  |> Array.to_list

let from_elem elem : Text.Module.Field.t list =
  Array.map
    (fun (elem : Binary.Elem.t) ->
      let elem = convert_elem elem in
      Text.Module.Field.Elem elem )
    elem
  |> Array.to_list

let from_data data : Text.Module.Field.t list =
  Array.map
    (fun (data : Binary.Data.t) ->
      let data = convert_data data in
      Text.Module.Field.Data data )
    data
  |> Array.to_list

let from_exports (exports : Binary.Module.Exports.t) : Text.Module.Field.t list
    =
  let global =
    Array.map
      (fun ({ name; id } : Binary.Export.t) ->
        let id = Some (Text.Raw id) in
        Text.Module.Field.Export { name; typ = Global id } )
      exports.global
  in

  let mem =
    Array.map
      (fun ({ name; id } : Binary.Export.t) ->
        let id = Some (Text.Raw id) in
        Text.Module.Field.Export { name; typ = Mem id } )
      exports.mem
  in

  let table =
    Array.map
      (fun ({ name; id } : Binary.Export.t) ->
        let id = Some (Text.Raw id) in
        Text.Module.Field.Export { name; typ = Table id } )
      exports.table
  in

  let func =
    Array.map
      (fun ({ name; id } : Binary.Export.t) ->
        let id = Some (Text.Raw id) in
        Text.Module.Field.Export { name; typ = Func id } )
      exports.func
  in

  let tag =
    Array.map
      (fun ({ name; id } : Binary.Export.t) ->
        let id = Some (Text.Raw id) in
        Text.Module.Field.Export { name; typ = Tag id } )
      exports.tag
  in

  Array.to_list global @ Array.to_list mem @ Array.to_list table
  @ Array.to_list func @ Array.to_list tag

let from_start = function
  | None -> []
  | Some n -> [ Text.Module.Field.Start (Raw n) ]

let modul
  { Binary.Module.id
  ; type_defs
  ; global
  ; table
  ; mem
  ; func
  ; elem
  ; data
  ; start
  ; exports
  ; tag
  ; _
  } =
  let fields =
    from_type_defs type_defs @ from_global global @ from_table table
    @ from_mem mem @ from_tag tag @ from_func func @ from_elem elem
    @ from_data data @ from_exports exports @ from_start start
  in
  let imported, locals =
    List.partition_map
      (function
        | Text.Module.Field.Import _ as import -> Either.Left import
        | local -> Either.Right local )
      fields
  in
  let fields = imported @ locals in

  { Text.Module.id; fields }
