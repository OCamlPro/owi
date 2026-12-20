(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

(* binary format specification:
   https://webassembly.github.io/spec/core/binary/modules.html#binary-importsec *)

open Binary
open Syntax

let parse_fail format = Fmt.kstr (fun msg -> Error (`Parse_fail msg)) format

module Input : sig
  type t

  val is_empty : t -> bool

  val size : t -> int

  val sub_suffix : int -> t -> t Result.t

  val sub_prefix : int -> t -> t Result.t

  val get : int -> t -> char option

  val as_string : t -> string

  val of_string : string -> t

  val sub : pos:int -> len:int -> t -> t Result.t
end = struct
  type t =
    { bytes : string
    ; pt : int
    ; size : int
    }

  let size s = s.size

  let is_empty input = input.size = 0

  let of_string str =
    let size = String.length str in
    { bytes = str; pt = 0; size }

  let sub ~pos ~len input =
    if pos <= input.size && len <= input.size - pos then
      Ok { input with pt = input.pt + pos; size = len }
    else parse_fail "length out of bounds in section"

  let sub_suffix pos input = sub ~pos ~len:(input.size - pos) input

  let sub_prefix len input = sub ~pos:0 ~len input

  let get n input =
    if n < input.size then Some (String.get input.bytes (input.pt + n))
    else None

  let as_string input = String.sub input.bytes input.pt input.size
end

let string_of_char_list char_list =
  let buf = Buffer.create 64 in
  List.iter (Buffer.add_char buf) char_list;
  Buffer.contents buf

let read_byte ~msg input =
  match Input.get 0 input with
  | None -> parse_fail "%s" msg
  | Some c ->
    let+ next_input = Input.sub_suffix 1 input in
    (c, next_input)

(* https://en.wikipedia.org/wiki/LEB128#Unsigned_LEB128 *)
let read_UN n input =
  let rec aux n input =
    let* () =
      if n <= 0 then parse_fail "integer representation too long (read_UN 1)"
      else Ok ()
    in
    let* b, input =
      read_byte ~msg:"integer representation too long (read_UN 2)" input
    in
    let b = Char.code b in
    let* () =
      if n >= 7 || b land 0x7f < 1 lsl n then Ok ()
      else parse_fail "integer too large"
    in
    let x = Int64.of_int (b land 0x7f) in
    if b land 0x80 = 0 then Ok (x, input)
    else
      (* TODO: make this tail-rec *)
      let+ i64, input = aux (n - 7) input in
      (Int64.logor x (Int64.shl i64 7L), input)
  in
  aux n input

let read_U32 input =
  let+ i64, input = read_UN 32 input in
  (Int64.to_int i64, input)

(* https://en.wikipedia.org/wiki/LEB128#Signed_LEB128 *)
let read_SN n input =
  let rec aux n input =
    let* () =
      if n <= 0 then parse_fail "integer representation too long (read_SN 1)"
      else Ok ()
    in
    let* b, input =
      read_byte ~msg:"integer representation too long (read_SN 2)" input
    in
    let b = Char.code b in
    let mask = (-1 lsl (n - 1)) land 0x7f in
    let* () =
      if n >= 7 || b land mask = 0 || b land mask = mask then Ok ()
      else parse_fail "integer too large"
    in
    let x = Int64.of_int (b land 0x7f) in
    if b land 0x80 = 0 then
      let x =
        if b land 0x40 = 0 then x else Int64.(logor x (logxor (-1L) 0x7fL))
      in
      Ok (x, input)
    else
      (* TODO: make this tail-rec *)
      let+ i64, input = aux (n - 7) input in
      (Int64.logor x (Int64.shl i64 7L), input)
  in
  aux n input

let read_S7 input =
  let+ i64, input = read_SN 7 input in
  (Int64.to_int i64, input)

let read_S32 input =
  let+ i64, input = read_SN 32 input in
  (Int64.to_int32 i64, input)

let read_S33 input =
  let+ i64, input = read_SN 33 input in
  (i64, input)

let read_S64 input =
  let+ i64, input = read_SN 64 input in
  (i64, input)

let read_F32 input =
  let i32_of_byte input =
    let+ b, input = read_byte ~msg:"read_F32" input in
    (Int32.of_int (int_of_char b), input)
  in
  let* i1, input = i32_of_byte input in
  let* i2, input = i32_of_byte input in
  let* i3, input = i32_of_byte input in
  let+ i4, input = i32_of_byte input in
  let i32 = Int32.shl i4 24l in
  let i32 = Int32.logor i32 (Int32.shl i3 16l) in
  let i32 = Int32.logor i32 (Int32.shl i2 8l) in
  let i32 = Int32.logor i32 i1 in
  (Float32.of_bits i32, input)

let read_u8 input =
  let+ b, input = read_byte ~msg:"read_u8" input in
  (int_of_char b, input)

let read_F64 input =
  let i64_of_byte input =
    let+ b, input = read_byte ~msg:"read_F64" input in
    (Int64.of_int (int_of_char b), input)
  in
  let* i1, input = i64_of_byte input in
  let* i2, input = i64_of_byte input in
  let* i3, input = i64_of_byte input in
  let* i4, input = i64_of_byte input in
  let* i5, input = i64_of_byte input in
  let* i6, input = i64_of_byte input in
  let* i7, input = i64_of_byte input in
  let+ i8, input = i64_of_byte input in
  let i64 = Int64.shl i8 56L in
  let i64 = Int64.logor i64 (Int64.shl i7 48L) in
  let i64 = Int64.logor i64 (Int64.shl i6 40L) in
  let i64 = Int64.logor i64 (Int64.shl i5 32L) in
  let i64 = Int64.logor i64 (Int64.shl i4 24L) in
  let i64 = Int64.logor i64 (Int64.shl i3 16L) in
  let i64 = Int64.logor i64 (Int64.shl i2 8L) in
  let i64 = Int64.logor i64 i1 in
  (Float64.of_bits i64, input)

let vector parse_elt input =
  let* nb_elt, input = read_U32 input in
  let rec loop loop_id input acc =
    if nb_elt = loop_id then Ok (List.rev acc, input)
    else
      let* acc_elt, input = parse_elt loop_id input in
      let acc = acc_elt :: acc in
      loop (loop_id + 1) input acc
  in
  loop 0 input []

let vector_no_id f input = vector (fun _id -> f) input

let check_end_opcode ?unexpected_eoi_msg input =
  let msg = Option.value unexpected_eoi_msg ~default:"END opcode expected" in
  match read_byte ~msg input with
  | Ok ('\x0B', input) -> Ok input
  | Ok (c, _input) ->
    parse_fail "END opcode expected (got %s instead)" (Char.escaped c)
  | Error _ as e -> e

let check_zero_opcode ?(msg = "data count section required") input =
  match read_byte ~msg input with
  | Ok ('\x00', input) -> Ok input
  | Ok (c, _input) -> parse_fail "%s (got %s instead)" msg (Char.escaped c)
  | Error _ as e -> e

let read_bytes ~msg input = vector_no_id (read_byte ~msg) input

let read_indice input : (indice * Input.t, _) result =
  let+ indice, input = read_U32 input in
  (indice, input)

let read_numtype input : (Text.num_type * Input.t) Result.t =
  let* b, input = read_S7 input in
  match b with
  | -0x01 -> Ok ((Text.I32 : Text.num_type), input)
  | -0x02 -> Ok (I64, input)
  | -0x03 -> Ok (F32, input)
  | -0x04 -> Ok (F64, input)
  | -0x05 -> Ok (V128, input)
  | b -> parse_fail "malformed number type: %d" b

let read_vectype input =
  let* b, _input = read_S7 input in
  match b with
  | -0x05 ->
    (* V128 *)
    Error (`Unimplemented "simd binary parsing")
  | b -> parse_fail "malformed vector type: %d" b

let read_abs_heap_type b input =
  match b with
  | -0x17 -> Ok (Exn_ht, input)
  | -0x16 -> Ok (Array_ht, input)
  | -0x15 -> Ok (Struct_ht, input)
  | -0x14 -> Ok (I31_ht, input)
  | -0x13 -> Ok (Eq_ht, input)
  | -0x12 -> Ok (Any_ht, input)
  | -0x11 -> Ok (Extern_ht, input)
  | -0x10 -> Ok (Func_ht, input)
  | -0x0F -> Ok (None_ht, input)
  | -0x0E -> Ok (NoExtern_ht, input)
  | -0x0D -> Ok (NoFunc_ht, input)
  | -0x0C -> Ok (NoExn_ht, input)
  | _ -> parse_fail "malformed reference type: %d" b

let read_heap_type input =
  match read_SN 33 input with
  | Ok (i, input) when not (Int64.lt i 0L) ->
    let id = Int64.to_int (Int64.logand i 0xFFFF_FFFFL) in
    Ok (TypeUse id, input)
  | _ ->
    let* b, input = read_S7 input in
    read_abs_heap_type b input

let read_reftype input : ((Text.nullable * Binary.heap_type) * Input.t) Result.t
    =
  let* b1, input = read_S7 input in
  match b1 with
  | -0x1d ->
    (* 0x63 *)
    let* ht, input = read_heap_type input in
    Ok (((Text.Null : Text.nullable), ht), input)
  | -0x1c ->
    (* 0x64 *)
    let* ht, input = read_heap_type input in
    Ok ((Text.No_null, ht), input)
  | _ ->
    let* ht, input = read_abs_heap_type b1 input in
    Ok (((Text.Null : Text.nullable), ht), input)

let read_valtype input =
  match read_numtype input with
  | Ok (t, input) -> Ok (Binary.Num_type t, input)
  | Error _ -> (
    match read_vectype input with
    | Ok (_t, _input) -> Error (`Unimplemented "simd binary parsing")
    | Error _ -> (
      match read_reftype input with
      | Ok (t, input) -> Ok (Ref_type t, input)
      | Error _ as e -> e ) )

let read_valtypes input = vector_no_id read_valtype input

let read_mut input =
  let* b, input = read_byte ~msg:"read_mut" input in
  match b with
  | '\x00' -> Ok ((Text.Const : Text.mut), input)
  | '\x01' -> Ok (Var, input)
  | _c -> parse_fail "malformed mutability"

let read_table_limits input =
  let* b, input =
    read_byte ~msg:"unexpected end of section or function (read_limits)" input
  in
  match b with
  | '\x00' ->
    let+ min, input = read_UN 32 input in
    (Binary.Table.Type.I32 { min = Int64.to_int32 min; max = None }, input)
  | '\x01' ->
    let* min, input = read_UN 32 input in
    let+ max, input = read_UN 32 input in
    ( Binary.Table.Type.I32
        { min = Int64.to_int32 min; max = Some (Int64.to_int32 max) }
    , input )
  | '\x04' ->
    let+ min, input = read_UN 64 input in
    (Binary.Table.Type.I64 { min; max = None }, input)
  | '\x05' ->
    let* min, input = read_UN 64 input in
    let+ max, input = read_UN 64 input in
    (Binary.Table.Type.I64 { min; max = Some max }, input)
  | _c -> parse_fail "integer too large (read_limits)"

let read_memory_limits input =
  let* b, input =
    read_byte ~msg:"unexpected end of section or function (read_limits)" input
  in
  match b with
  | '\x00' ->
    let+ min, input = read_UN 32 input in
    (Binary.Mem.Type.I32 { min = Int64.to_int32 min; max = None }, input)
  | '\x01' ->
    let* min, input = read_UN 32 input in
    let+ max, input = read_UN 32 input in
    ( Binary.Mem.Type.I32
        { min = Int64.to_int32 min; max = Some (Int64.to_int32 max) }
    , input )
  | '\x04' ->
    let+ min, input = read_indice input in
    (Binary.Mem.Type.I64 { min; max = None }, input)
  | '\x05' ->
    let* min, input = read_indice input in
    let+ max, input = read_indice input in
    (Binary.Mem.Type.I64 { min; max = Some max }, input)
  | _c -> parse_fail "integer too large (read_limits)"

let is_malformed align_raw =
  let reserved_mask = Int32.lognot 0x7Fl in
  Int32.lt 0l (Int32.logand align_raw reserved_mask)

let read_memarg max_align input =
  let* align, input = read_UN 32 input in
  let align = Int64.to_int32 align in
  let has_memidx = Int32.ne (Int32.logand align 0x40l) 0l in
  let* memidx, align, input =
    if has_memidx then
      let+ memidx, input = read_indice input in
      (* Unset the 6th bit *)
      (memidx, Int32.logand align (Int32.lognot 0x40l), input)
    else Ok (0, align, input)
  in
  if is_malformed align then parse_fail "malformed memop flags"
  else if Int32.to_int align > max_align then
    (* TODO: move this to validation phase *)
    parse_fail "alignment must not be larger than natural"
  else
    let+ offset, input = read_U32 input in
    let offset = Int64.of_int offset in
    (memidx, { Binary.align; offset }, input)

let read_castop input =
  let* b, input =
    read_byte ~msg:"unexpected end of section or function (read_castop)" input
  in
  match b with
  | '\x00' -> Ok (Text.No_null, Text.No_null, input)
  | '\x01' -> Ok (Text.Null, Text.No_null, input)
  | '\x02' -> Ok (Text.No_null, Text.Null, input)
  | '\x03' -> Ok (Text.Null, Text.Null, input)
  | _ -> parse_fail "integer too large (read_castop)"

let read_FB input =
  let* i, input = read_U32 input in
  match i with
  | 0 ->
    let+ id, input = read_indice input in
    (Simple (Struct (New id)), input)
  | 1 ->
    let+ id, input = read_indice input in
    (Simple (Struct (New_default id)), input)
  | 2 ->
    let* id, input = read_indice input in
    let+ i, input = read_indice input in
    (Simple (Struct (Get (id, i))), input)
  | 3 ->
    let* id, input = read_indice input in
    let+ i, input = read_indice input in
    (Simple (Struct (Get_s (id, i))), input)
  | 4 ->
    let* id, input = read_indice input in
    let+ i, input = read_indice input in
    (Simple (Struct (Get_u (id, i))), input)
  | 5 ->
    let* id, input = read_indice input in
    let+ i, input = read_indice input in
    (Simple (Struct (Set (id, i))), input)
  | 6 ->
    let+ id, input = read_indice input in
    (Simple (Array (New id)), input)
  | 7 ->
    let+ id, input = read_indice input in
    (Simple (Array (New_default id)), input)
  | 8 ->
    let* id, input = read_indice input in
    let+ i, input = read_S32 input in
    (Simple (Array (New_fixed (id, i))), input)
  | 9 ->
    let* id1, input = read_indice input in
    let+ id2, input = read_indice input in
    (Simple (Array (New_data (id1, id2))), input)
  | 10 ->
    let* id1, input = read_indice input in
    let+ id2, input = read_indice input in
    (Simple (Array (New_elem (id1, id2))), input)
  | 11 ->
    let+ id, input = read_indice input in
    (Simple (Array (Get id)), input)
  | 12 ->
    let+ id, input = read_indice input in
    (Simple (Array (Get_s id)), input)
  | 13 ->
    let+ id, input = read_indice input in
    (Simple (Array (Get_u id)), input)
  | 14 ->
    let+ id, input = read_indice input in
    (Simple (Array (Set id)), input)
  | 15 -> Ok (Simple (Array Len), input)
  | 16 ->
    let+ id, input = read_indice input in
    (Simple (Array (Fill id)), input)
  | 17 ->
    let* id1, input = read_indice input in
    let+ id2, input = read_indice input in
    (Simple (Array (Copy (id1, id2))), input)
  | 18 ->
    let* id1, input = read_indice input in
    let+ id2, input = read_indice input in
    (Simple (Array (Init_data (id1, id2))), input)
  | 19 ->
    let* id1, input = read_indice input in
    let+ id2, input = read_indice input in
    (Simple (Array (Init_elem (id1, id2))), input)
  | 20 ->
    let+ ht, input = read_heap_type input in
    (Simple (Ref (Test (No_null, ht))), input)
  | 21 ->
    let+ ht, input = read_heap_type input in
    (Simple (Ref (Test (Null, ht))), input)
  | 22 ->
    let+ ht, input = read_heap_type input in
    (Simple (Ref (Cast (No_null, ht))), input)
  | 23 ->
    let+ ht, input = read_heap_type input in
    (Simple (Ref (Cast (Null, ht))), input)
  | 24 ->
    let* n1, n2, input = read_castop input in
    let* id, input = read_indice input in
    let* ht1, input = read_heap_type input in
    let+ ht2, input = read_heap_type input in
    (Br_on_cast (id, (n1, ht1), (n2, ht2)), input)
  | 25 ->
    let* n1, n2, input = read_castop input in
    let* id, input = read_indice input in
    let* ht1, input = read_heap_type input in
    let+ ht2, input = read_heap_type input in
    (Br_on_cast_fail (id, (n1, ht1), (n2, ht2)), input)
  | 26 -> Ok (Simple Any_convert_extern, input)
  | 27 -> Ok (Simple Extern_convert_any, input)
  | 28 -> Ok (Simple (I31 Ref), input)
  | 29 -> Ok (Simple (I31 Get_s), input)
  | 30 -> Ok (Simple (I31 Get_u), input)
  | i -> parse_fail "illegal opcode (1) %i" i

let read_FC input =
  let* i, input = read_U32 input in
  match i with
  | 0 -> Ok (I32 (Trunc_sat_f_s S32), input)
  | 1 -> Ok (I32 (Trunc_sat_f_u S32), input)
  | 2 -> Ok (I32 (Trunc_sat_f_s S64), input)
  | 3 -> Ok (I32 (Trunc_sat_f_u S64), input)
  | 4 -> Ok (I64 (Trunc_sat_f_s S32), input)
  | 5 -> Ok (I64 (Trunc_sat_f_u S32), input)
  | 6 -> Ok (I64 (Trunc_sat_f_s S64), input)
  | 7 -> Ok (I64 (Trunc_sat_f_u S64), input)
  | 8 ->
    let* dataidx, input = read_indice input in
    let* memidx, input = read_indice input in
    let+ input = check_zero_opcode input in
    (Memory (Init (memidx, dataidx)), input)
  | 9 ->
    let+ dataidx, input = read_indice input in
    (Data (Drop dataidx), input)
  | 10 ->
    let* id1, input = read_indice input in
    let+ id2, input = read_indice input in
    (Memory (Copy (id1, id2)), input)
  | 11 ->
    let+ id, input = read_indice input in
    (Memory (Fill id), input)
  | 12 ->
    let* elemidx, input = read_indice input in
    let+ tableidx, input = read_indice input in
    (Table (Init (tableidx, elemidx)), input)
  | 13 ->
    let+ elemidx, input = read_indice input in
    (Elem (Drop elemidx), input)
  | 14 ->
    let* tableidx1, input = read_indice input in
    let+ tableidx2, input = read_indice input in
    (Table (Copy (tableidx1, tableidx2)), input)
  | 15 ->
    let+ tableidx, input = read_indice input in
    (Table (Grow tableidx), input)
  | 16 ->
    let+ tableidx, input = read_indice input in
    (Table (Size tableidx), input)
  | 17 ->
    let+ tableidx, input = read_indice input in
    (Table (Fill tableidx), input)
  | i -> parse_fail "illegal opcode (read_FC) %i" i

let read_FD input =
  let* i, input = read_U32 input in
  match i with
  | 0x00 ->
    let+ indice, memarg, input = read_memarg 128 input in
    (V128 (Load (indice, memarg)), input)
  | 0x03 ->
    let+ indice, memarg, input = read_memarg 128 input in
    (V128 (Load16x4_s (indice, memarg)), input)
  | 0x04 ->
    let+ indice, memarg, input = read_memarg 128 input in
    (V128 (Load16x4_u (indice, memarg)), input)
  | 0x0b ->
    let+ indice, memarg, input = read_memarg 128 input in
    (V128 (Store (indice, memarg)), input)
  | 0x0C ->
    let* data = Input.sub_prefix 16 input in
    let+ input = Input.sub_suffix 16 input in
    let data = Input.as_string data in
    let high = String.get_int64_le data 0 in
    let low = String.get_int64_le data 8 in
    let v128 = Concrete_v128.of_i64x2 high low in
    (V128 (Const v128), input)
  | 0x0D ->
    let* i0, input = read_u8 input in
    let* i1, input = read_u8 input in
    let* i2, input = read_u8 input in
    let* i3, input = read_u8 input in
    let* i4, input = read_u8 input in
    let* i5, input = read_u8 input in
    let* i6, input = read_u8 input in
    let* i7, input = read_u8 input in
    let* i8, input = read_u8 input in
    let* i9, input = read_u8 input in
    let* i10, input = read_u8 input in
    let* i11, input = read_u8 input in
    let* i12, input = read_u8 input in
    let* i13, input = read_u8 input in
    let* i14, input = read_u8 input in
    let* i15, input = read_u8 input in
    let is =
      [| i0; i1; i2; i3; i4; i5; i6; i7; i8; i9; i10; i11; i12; i13; i14; i15 |]
    in
    Ok (I8x16 (Shuffle is), input)
  | 0x0E -> Ok (I8x16 Swizzle, input)
  | 0x0F -> Ok (I8x16 Splat, input)
  | 0x10 -> Ok (I16x8 Splat, input)
  | 0x11 -> Ok (I32x4 Splat, input)
  | 0x12 -> Ok (I64x2 Splat, input)
  | 0x18 ->
    let* n, input = read_u8 input in
    Ok (I16x8 (Extract_lane_s n), input)
  | 0x19 ->
    let* n, input = read_u8 input in
    Ok (I16x8 (Extract_lane_u n), input)
  | 0x1B ->
    let* n, input = read_u8 input in
    Ok (I32x4 (Extract_lane n), input)
  | 0x1C ->
    let* n, input = read_u8 input in
    Ok (I32x4 (Replace_lane n), input)
  | 0x23 -> Ok (I8x16 Eq, input)
  | 0x24 -> Ok (I8x16 Ne, input)
  | 0x25 -> Ok (I8x16 Lt_s, input)
  | 0x26 -> Ok (I8x16 Lt_u, input)
  | 0x27 -> Ok (I8x16 Gt_s, input)
  | 0x28 -> Ok (I8x16 Gt_u, input)
  | 0x29 -> Ok (I8x16 Le_s, input)
  | 0x2A -> Ok (I8x16 Le_u, input)
  | 0x2B -> Ok (I8x16 Ge_s, input)
  | 0x2C -> Ok (I8x16 Ge_u, input)
  | 0x2D -> Ok (I16x8 Eq, input)
  | 0x2E -> Ok (I16x8 Ne, input)
  | 0x2F -> Ok (I16x8 Lt_s, input)
  | 0x30 -> Ok (I16x8 Lt_u, input)
  | 0x31 -> Ok (I16x8 Gt_s, input)
  | 0x32 -> Ok (I16x8 Gt_u, input)
  | 0x33 -> Ok (I16x8 Le_s, input)
  | 0x34 -> Ok (I16x8 Le_u, input)
  | 0x35 -> Ok (I16x8 Ge_s, input)
  | 0x36 -> Ok (I16x8 Ge_u, input)
  | 0x37 -> Ok (I32x4 Eq, input)
  | 0x38 -> Ok (I32x4 Ne, input)
  | 0x39 -> Ok (I32x4 Lt_s, input)
  | 0x3A -> Ok (I32x4 Lt_u, input)
  | 0x3B -> Ok (I32x4 Gt_s, input)
  | 0x3C -> Ok (I32x4 Gt_u, input)
  | 0x3D -> Ok (I32x4 Le_s, input)
  | 0x3E -> Ok (I32x4 Le_u, input)
  | 0x3F -> Ok (I32x4 Ge_s, input)
  | 0x40 -> Ok (I32x4 Ge_u, input)
  | 0x4D -> Ok (V128 Not, input)
  | 0x4E -> Ok (V128 And, input)
  | 0x50 -> Ok (V128 Or, input)
  | 0x53 -> Ok (V128 Any_true, input)
  | 0x56 ->
    let* idx, memarg, input = read_memarg 128 input in
    let+ n, input = read_u8 input in
    (V128 (Load32_lane (idx, memarg, n)), input)
  | 0x5C ->
    let+ idx, memarg, input = read_memarg 128 input in
    (V128 (Load64_zero (idx, memarg)), input)
  | 0x60 -> Ok (I8x16 Abs, input)
  | 0x61 -> Ok (I8x16 Neg, input)
  | 0x62 -> Ok (I8x16 Popcnt, input)
  | 0x63 -> Ok (I8x16 All_true, input)
  | 0x64 -> Ok (I8x16 Bitmask, input)
  | 0x6E -> Ok (I8x16 Add, input)
  | 0x71 -> Ok (I8x16 Sub, input)
  | 0x8E -> Ok (I16x8 Add, input)
  | 0x91 -> Ok (I16x8 Sub, input)
  | 0x95 -> Ok (I16x8 Mul, input)
  | 0xA7 -> Ok (I32x4 Extend_low_i16x8_s, input)
  | 0xA8 -> Ok (I32x4 Extend_high_i16x8_s, input)
  | 0xA9 -> Ok (I32x4 Extend_low_i16x8_u, input)
  | 0xAA -> Ok (I32x4 Extend_high_i16x8_u, input)
  | 0xAB -> Ok (I32x4 Shl, input)
  | 0xAC -> Ok (I32x4 Shr_s, input)
  | 0xAD -> Ok (I32x4 Shr_u, input)
  | 0xAE -> Ok (I32x4 Add, input)
  | 0xB1 -> Ok (I32x4 Sub, input)
  | 0xB5 -> Ok (I32x4 Mul, input)
  | 0xC8 -> Ok (I64x2 Extend_low_i32x4_s, input)
  | 0xC9 -> Ok (I64x2 Extend_low_i32x4_u, input)
  | 0xCE -> Ok (I64x2 Add, input)
  | 0xD1 -> Ok (I64x2 Sub, input)
  | 0xD5 -> Ok (I64x2 Mul, input)
  | 0xD6 -> Ok (I64x2 Eq, input)
  | 0xD7 -> Ok (I64x2 Ne, input)
  | 0xD8 -> Ok (I64x2 Lt_s, input)
  | 0xD9 -> Ok (I64x2 Gt_s, input)
  | 0xDA -> Ok (I64x2 Le_s, input)
  | 0xDB -> Ok (I64x2 Ge_s, input)
  | i -> parse_fail "illegal opcode (read_FD) 0x%02X" i

let block_type_of_type_idx types idx =
  (* TODO: this is a ugly hack, it is necessary for now and should be removed at some point... *)
  if idx < 0 || idx >= Array.length types then parse_fail "unknown type %d" idx
  else
    match types.(idx) with
    | { final = true; ids = []; ct = Def_func_t (pt, rt) } ->
      Ok (Some idx, (pt, rt))
    | _ -> parse_fail "type %d is not a function type" idx

let read_block_type types input =
  match read_S33 input with
  | Ok (i, input) when Int64.le 0L i ->
    let+ block_type = block_type_of_type_idx types (Int64.to_int i) in
    (block_type, input)
  | Error _ | Ok _ ->
    begin match read_byte ~msg:"read_block_type" input with
    | Ok ('\x40', input) -> Ok ((None, ([], [])), input)
    | Error _ | Ok _ ->
      let* vt, input = read_valtype input in
      let pt, rt = ([], [ vt ]) in
      Ok ((None, (pt, rt)), input)
    end

let rec read_instr types input =
  let* b, input = read_byte ~msg:"read_instr" input in
  match b with
  | '\x00' -> Ok (Simple Unreachable, input)
  | '\x01' -> Ok (Simple Nop, input)
  | '\x02' ->
    let* bt, input = read_block_type types input in
    let* expr, input = read_expr types input in
    let+ input = check_end_opcode input in
    (Block (None, Some bt, expr), input)
  | '\x03' ->
    let* bt, input = read_block_type types input in
    let* expr, input = read_expr types input in
    let+ input = check_end_opcode input in
    (Loop (None, Some bt, expr), input)
  | '\x04' ->
    let* bt, input = read_block_type types input in
    let* expr1, input = read_expr types input in
    let* expr2, input =
      begin match read_byte ~msg:"read_instr (0x04)" input with
      | Ok ('\x05', input) -> read_expr types input
      | Ok _ | Error _ -> Ok (Annotated.dummy [], input)
      end
    in
    let+ input = check_end_opcode input in
    (If_else (None, Some bt, expr1, expr2), input)
  | '\x05' -> parse_fail "misplaced ELSE opcode"
  | '\x08' ->
    let+ tagidx, input = read_indice input in
    (Throw tagidx, input)
  | '\x0A' -> Ok (Throw_ref, input)
  | '\x1F' ->
    let* bt, input = read_block_type types input in
    let read_catch input =
      let* b, input = read_byte ~msg:"read_catch" input in
      match b with
      | '\x00' ->
        let* tagidx, input = read_indice input in
        let+ labelidx, input = read_indice input in
        (Catch (tagidx, labelidx), input)
      | '\x01' ->
        let* tagidx, input = read_indice input in
        let+ labelidx, input = read_indice input in
        (Catch_ref (tagidx, labelidx), input)
      | '\x02' ->
        let+ labelidx, input = read_indice input in
        (Catch_all labelidx, input)
      | '\x03' ->
        let+ labelidx, input = read_indice input in
        (Catch_all_ref labelidx, input)
      | c -> parse_fail "illegal catch clause 0x%02X" (Char.code c)
    in
    let* catches, input = vector_no_id read_catch input in
    let* expr, input = read_expr types input in
    let+ input = check_end_opcode input in
    (Try_table (None, Some bt, catches, expr), input)
  | '\x0B' -> parse_fail "misplaced END opcode"
  | '\x0C' ->
    let+ labelidx, input = read_indice input in
    (Br labelidx, input)
  | '\x0D' ->
    let+ labelidx, input = read_indice input in
    (Br_if labelidx, input)
  | '\x0E' ->
    let* xs, input = vector_no_id read_indice input in
    let xs = Array.of_list xs in
    let+ x, input = read_indice input in
    (Br_table (xs, x), input)
  | '\x0F' -> Ok (Return, input)
  | '\x10' ->
    let+ funcidx, input = read_indice input in
    (Call funcidx, input)
  | '\x11' ->
    let* typeidx, input = read_indice input in
    let* tableidx, input = read_indice input in
    let+ bt = block_type_of_type_idx types typeidx in
    (Call_indirect (tableidx, bt), input)
  | '\x12' ->
    let+ funcidx, input = read_indice input in
    (Return_call funcidx, input)
  | '\x13' ->
    let* typeidx, input = read_indice input in
    let* tableidx, input = read_indice input in
    let+ bt = block_type_of_type_idx types typeidx in
    (Return_call_indirect (tableidx, bt), input)
  | '\x14' ->
    let+ funcidx, input = read_indice input in
    (Call_ref funcidx, input)
  | '\x15' ->
    let* typeidx, input = read_indice input in
    let+ bt = block_type_of_type_idx types typeidx in
    (Return_call_ref bt, input)
  | '\x1A' -> Ok (Simple Drop, input)
  | '\x1B' -> Ok (Simple (Select None), input)
  | '\x1C' ->
    let+ valtypes, input = read_valtypes input in
    (Simple (Select (Some valtypes)), input)
  | '\x20' ->
    let+ localidx, input = read_indice input in
    (Simple (Local (Get localidx)), input)
  | '\x21' ->
    let+ localidx, input = read_indice input in
    (Simple (Local (Set localidx)), input)
  | '\x22' ->
    let+ localidx, input = read_indice input in
    (Simple (Local (Tee localidx)), input)
  | '\x23' ->
    let+ globalidx, input = read_indice input in
    (Simple (Global (Get globalidx)), input)
  | '\x24' ->
    let+ globalidx, input = read_indice input in
    (Simple (Global (Set globalidx)), input)
  | '\x25' ->
    let+ tableidx, input = read_indice input in
    (Simple (Table (Get tableidx)), input)
  | '\x26' ->
    let+ tableidx, input = read_indice input in
    (Simple (Table (Set tableidx)), input)
  | '\x28' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Load (idx, memarg))), input)
  | '\x29' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Load (idx, memarg))), input)
  | '\x2A' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (F32 (Load (idx, memarg))), input)
  | '\x2B' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (F64 (Load (idx, memarg))), input)
  | '\x2C' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Load8_s (idx, memarg))), input)
  | '\x2D' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Load8_u (idx, memarg))), input)
  | '\x2E' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Load16_s (idx, memarg))), input)
  | '\x2F' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Load16_u (idx, memarg))), input)
  | '\x30' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Load8_s (idx, memarg))), input)
  | '\x31' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Load8_u (idx, memarg))), input)
  | '\x32' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Load16_s (idx, memarg))), input)
  | '\x33' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Load16_u (idx, memarg))), input)
  | '\x34' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I64 (Load32_s (idx, memarg))), input)
  | '\x35' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I64 (Load32_u (idx, memarg))), input)
  | '\x36' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Store (idx, memarg))), input)
  | '\x37' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Store (idx, memarg))), input)
  | '\x38' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (F32 (Store (idx, memarg))), input)
  | '\x39' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (F64 (Store (idx, memarg))), input)
  | '\x3A' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Store8 (idx, memarg))), input)
  | '\x3B' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I32 (Store16 (idx, memarg))), input)
  | '\x3C' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Store8 (idx, memarg))), input)
  | '\x3D' ->
    let+ idx, memarg, input = read_memarg 64 input in
    (Simple (I64 (Store16 (idx, memarg))), input)
  | '\x3E' ->
    let+ idx, memarg, input = read_memarg 32 input in
    (Simple (I64 (Store32 (idx, memarg))), input)
  | '\x3F' ->
    let+ id, input = read_indice input in
    (Simple (Memory (Size id)), input)
  | '\x40' ->
    let+ id, input = read_indice input in
    (Simple (Memory (Grow id)), input)
  | '\x41' ->
    let+ i32, input = read_S32 input in
    (Simple (I32 (Const i32)), input)
  | '\x42' ->
    let+ i64, input = read_S64 input in
    (Simple (I64 (Const i64)), input)
  | '\x43' ->
    let+ f32, input = read_F32 input in
    (Simple (F32 (Const f32)), input)
  | '\x44' ->
    let+ f64, input = read_F64 input in
    (Simple (F64 (Const f64)), input)
  | '\x45' -> Ok (Simple (I32 Eqz), input)
  | '\x46' -> Ok (Simple (I32 Eq), input)
  | '\x47' -> Ok (Simple (I32 Ne), input)
  | '\x48' -> Ok (Simple (I32 Lt_s), input)
  | '\x49' -> Ok (Simple (I32 Lt_u), input)
  | '\x4A' -> Ok (Simple (I32 Gt_s), input)
  | '\x4B' -> Ok (Simple (I32 Gt_u), input)
  | '\x4C' -> Ok (Simple (I32 Le_s), input)
  | '\x4D' -> Ok (Simple (I32 Le_u), input)
  | '\x4E' -> Ok (Simple (I32 Ge_s), input)
  | '\x4F' -> Ok (Simple (I32 Ge_u), input)
  | '\x50' -> Ok (Simple (I64 Eqz), input)
  | '\x51' -> Ok (Simple (I64 Eq), input)
  | '\x52' -> Ok (Simple (I64 Ne), input)
  | '\x53' -> Ok (Simple (I64 Lt_s), input)
  | '\x54' -> Ok (Simple (I64 Lt_u), input)
  | '\x55' -> Ok (Simple (I64 Gt_s), input)
  | '\x56' -> Ok (Simple (I64 Gt_u), input)
  | '\x57' -> Ok (Simple (I64 Le_s), input)
  | '\x58' -> Ok (Simple (I64 Le_u), input)
  | '\x59' -> Ok (Simple (I64 Ge_s), input)
  | '\x5A' -> Ok (Simple (I64 Ge_u), input)
  | '\x5B' -> Ok (Simple (F32 Eq), input)
  | '\x5C' -> Ok (Simple (F32 Ne), input)
  | '\x5D' -> Ok (Simple (F32 Lt), input)
  | '\x5E' -> Ok (Simple (F32 Gt), input)
  | '\x5F' -> Ok (Simple (F32 Le), input)
  | '\x60' -> Ok (Simple (F32 Ge), input)
  | '\x61' -> Ok (Simple (F64 Eq), input)
  | '\x62' -> Ok (Simple (F64 Ne), input)
  | '\x63' -> Ok (Simple (F64 Lt), input)
  | '\x64' -> Ok (Simple (F64 Gt), input)
  | '\x65' -> Ok (Simple (F64 Le), input)
  | '\x66' -> Ok (Simple (F64 Ge), input)
  | '\x67' -> Ok (Simple (I32 Clz), input)
  | '\x68' -> Ok (Simple (I32 Ctz), input)
  | '\x69' -> Ok (Simple (I32 Popcnt), input)
  | '\x6A' -> Ok (Simple (I32 Add), input)
  | '\x6B' -> Ok (Simple (I32 Sub), input)
  | '\x6C' -> Ok (Simple (I32 Mul), input)
  | '\x6D' -> Ok (Simple (I32 Div_s), input)
  | '\x6E' -> Ok (Simple (I32 Div_u), input)
  | '\x6F' -> Ok (Simple (I32 Rem_s), input)
  | '\x70' -> Ok (Simple (I32 Rem_u), input)
  | '\x71' -> Ok (Simple (I32 And), input)
  | '\x72' -> Ok (Simple (I32 Or), input)
  | '\x73' -> Ok (Simple (I32 Xor), input)
  | '\x74' -> Ok (Simple (I32 Shl), input)
  | '\x75' -> Ok (Simple (I32 Shr_s), input)
  | '\x76' -> Ok (Simple (I32 Shr_u), input)
  | '\x77' -> Ok (Simple (I32 Rotl), input)
  | '\x78' -> Ok (Simple (I32 Rotr), input)
  | '\x79' -> Ok (Simple (I64 Clz), input)
  | '\x7A' -> Ok (Simple (I64 Ctz), input)
  | '\x7B' -> Ok (Simple (I64 Popcnt), input)
  | '\x7C' -> Ok (Simple (I64 Add), input)
  | '\x7D' -> Ok (Simple (I64 Sub), input)
  | '\x7E' -> Ok (Simple (I64 Mul), input)
  | '\x7F' -> Ok (Simple (I64 Div_s), input)
  | '\x80' -> Ok (Simple (I64 Div_u), input)
  | '\x81' -> Ok (Simple (I64 Rem_s), input)
  | '\x82' -> Ok (Simple (I64 Rem_u), input)
  | '\x83' -> Ok (Simple (I64 And), input)
  | '\x84' -> Ok (Simple (I64 Or), input)
  | '\x85' -> Ok (Simple (I64 Xor), input)
  | '\x86' -> Ok (Simple (I64 Shl), input)
  | '\x87' -> Ok (Simple (I64 Shr_s), input)
  | '\x88' -> Ok (Simple (I64 Shr_u), input)
  | '\x89' -> Ok (Simple (I64 Rotl), input)
  | '\x8A' -> Ok (Simple (I64 Rotr), input)
  | '\x8B' -> Ok (Simple (F32 Abs), input)
  | '\x8C' -> Ok (Simple (F32 Neg), input)
  | '\x8D' -> Ok (Simple (F32 Ceil), input)
  | '\x8E' -> Ok (Simple (F32 Floor), input)
  | '\x8F' -> Ok (Simple (F32 Trunc), input)
  | '\x90' -> Ok (Simple (F32 Nearest), input)
  | '\x91' -> Ok (Simple (F32 Sqrt), input)
  | '\x92' -> Ok (Simple (F32 Add), input)
  | '\x93' -> Ok (Simple (F32 Sub), input)
  | '\x94' -> Ok (Simple (F32 Mul), input)
  | '\x95' -> Ok (Simple (F32 Div), input)
  | '\x96' -> Ok (Simple (F32 Min), input)
  | '\x97' -> Ok (Simple (F32 Max), input)
  | '\x98' -> Ok (Simple (F32 Copysign), input)
  | '\x99' -> Ok (Simple (F64 Abs), input)
  | '\x9A' -> Ok (Simple (F64 Neg), input)
  | '\x9B' -> Ok (Simple (F64 Ceil), input)
  | '\x9C' -> Ok (Simple (F64 Floor), input)
  | '\x9D' -> Ok (Simple (F64 Trunc), input)
  | '\x9E' -> Ok (Simple (F64 Nearest), input)
  | '\x9F' -> Ok (Simple (F64 Sqrt), input)
  | '\xA0' -> Ok (Simple (F64 Add), input)
  | '\xA1' -> Ok (Simple (F64 Sub), input)
  | '\xA2' -> Ok (Simple (F64 Mul), input)
  | '\xA3' -> Ok (Simple (F64 Div), input)
  | '\xA4' -> Ok (Simple (F64 Min), input)
  | '\xA5' -> Ok (Simple (F64 Max), input)
  | '\xA6' -> Ok (Simple (F64 Copysign), input)
  | '\xA7' -> Ok (Simple (I32 Wrap_i64), input)
  | '\xA8' -> Ok (Simple (I32 (Trunc_f_s S32)), input)
  | '\xA9' -> Ok (Simple (I32 (Trunc_f_u S32)), input)
  | '\xAA' -> Ok (Simple (I32 (Trunc_f_s S64)), input)
  | '\xAB' -> Ok (Simple (I32 (Trunc_f_u S64)), input)
  | '\xAC' -> Ok (Simple (I64 Extend_i32_s), input)
  | '\xAD' -> Ok (Simple (I64 Extend_i32_u), input)
  | '\xAE' -> Ok (Simple (I64 (Trunc_f_s S32)), input)
  | '\xAF' -> Ok (Simple (I64 (Trunc_f_u S32)), input)
  | '\xB0' -> Ok (Simple (I64 (Trunc_f_s S64)), input)
  | '\xB1' -> Ok (Simple (I64 (Trunc_f_u S64)), input)
  | '\xB2' -> Ok (Simple (F32 (Convert_i_s S32)), input)
  | '\xB3' -> Ok (Simple (F32 (Convert_i_u S32)), input)
  | '\xB4' -> Ok (Simple (F32 (Convert_i_s S64)), input)
  | '\xB5' -> Ok (Simple (F32 (Convert_i_u S64)), input)
  | '\xB6' -> Ok (Simple (F32 Demote_f64), input)
  | '\xB7' -> Ok (Simple (F64 (Convert_i_s S32)), input)
  | '\xB8' -> Ok (Simple (F64 (Convert_i_u S32)), input)
  | '\xB9' -> Ok (Simple (F64 (Convert_i_s S64)), input)
  | '\xBA' -> Ok (Simple (F64 (Convert_i_u S64)), input)
  | '\xBB' -> Ok (Simple (F64 Promote_f32), input)
  | '\xBC' -> Ok (Simple (I32 (Reinterpret_f S32)), input)
  | '\xBD' -> Ok (Simple (I64 (Reinterpret_f S64)), input)
  | '\xBE' -> Ok (Simple (F32 (Reinterpret_i S32)), input)
  | '\xBF' -> Ok (Simple (F64 (Reinterpret_i S64)), input)
  | '\xC0' -> Ok (Simple (I32 Extend8_s), input)
  | '\xC1' -> Ok (Simple (I32 Extend16_s), input)
  | '\xC2' -> Ok (Simple (I64 Extend8_s), input)
  | '\xC3' -> Ok (Simple (I64 Extend16_s), input)
  | '\xC4' -> Ok (Simple (I64 Extend32_s), input)
  | '\xD0' ->
    let+ (_null, reftype), input = read_reftype input in
    (Simple (Ref (Null reftype)), input)
  | '\xD1' -> Ok (Simple (Ref Is_null), input)
  | '\xD2' ->
    let+ funcidx, input = read_indice input in
    (Simple (Ref (Func funcidx)), input)
  | '\xD3' -> Ok (Simple (Ref Eq), input)
  | '\xD4' -> Ok (Simple (Ref As_non_null), input)
  | '\xD5' ->
    let+ idx, input = read_indice input in
    (Br_on_null idx, input)
  | '\xD6' ->
    let+ idx, input = read_indice input in
    (Br_on_non_null idx, input)
  | '\xFB' -> read_FB input
  | '\xFC' ->
    let+ i, input = read_FC input in
    (Simple i, input)
  | '\xFD' ->
    let+ i, input = read_FD input in
    (Simple i, input)
  | c ->
    Log.debug (fun m -> m "while parsing in read_instr");
    parse_fail "illegal opcode %2x" (Char.code c)

and read_expr types input =
  let rec aux acc input =
    match read_byte ~msg:"read_expr" input with
    | Ok (('\x05' | '\x0B'), _) | Error _ ->
      let acc = List.rev acc |> Annotated.dummy in
      Ok (acc, input)
    | Ok ('\xd2', input) -> begin
      let* id, input = read_indice input in
      let instr = Annotated.dummy (Simple (Ref (Func id))) in
      aux (instr :: acc) input
      end
    | Ok _ ->
      let* instr, input = read_instr types input in
      let instr = Annotated.dummy instr in
      aux (instr :: acc) input
  in
  aux [] input

let read_const types input =
  let* c, input = read_expr types input in
  let+ input = check_end_opcode input in
  (c, input)

type import =
  | Func of int
  | Table of Binary.Table.Type.limits * Binary.ref_type * Text.expr option
  | Mem of Binary.Mem.Type.limits
  | Global of Text.mut * val_type
  | Tag of int

let magic_check str =
  if String.length str < 4 then parse_fail "unexpected end"
  else
    let magic = String.sub str 0 4 in
    if String.equal magic "\x00\x61\x73\x6d" then Ok ()
    else parse_fail "magic header not detected"

let version_check str =
  if String.length str < 8 then parse_fail "unexpected end"
  else
    let version = String.sub str 4 4 in
    if String.equal version "\x01\x00\x00\x00" then Ok ()
    else parse_fail "unknown binary version"

let check_section_id = function
  | '\x00' .. '\x0D' -> Ok ()
  | c -> parse_fail "malformed section id %s" (Char.escaped c)

let section_parse input ~expected_id default section_content_parse =
  match Input.get 0 input with
  | Some id when Char.equal id expected_id ->
    let* () = check_section_id id in
    let* input = Input.sub_suffix 1 input in
    let* () =
      if Input.size input = 0 then parse_fail "unexpected end" else Ok ()
    in
    let* size, input = read_U32 input in
    let* () =
      if size > Input.size input then parse_fail "length out of bounds"
      else Ok ()
    in
    let* section_input = Input.sub_prefix size input in
    let* next_input = Input.sub_suffix size input in
    let* res, after_section_input = section_content_parse section_input in
    if Input.size after_section_input > 0 then
      parse_fail "section size mismatch"
    else Ok (res, next_input)
  | None -> Ok (default, input)
  | Some id ->
    let* () = check_section_id id in
    Ok (default, input)

let parse_utf8_name input =
  let* () =
    if Input.size input = 0 then
      parse_fail "unexpected end of section or function"
    else Ok ()
  in
  let* name, input = read_bytes ~msg:"parse_utf8_name" input in
  let name = string_of_char_list name in
  let+ () = Wutf8.check_utf8 name in
  (name, input)

let section_custom input =
  let consume_to_end x input =
    let+ input = Input.sub ~pos:0 ~len:0 input in
    (x, input)
  in
  section_parse input ~expected_id:'\x00' None @@ fun input ->
  let* name, input = parse_utf8_name input in
  let+ (), input = consume_to_end () input in
  (Some name, input)

let read_storage_type input =
  let* b, input' = read_byte ~msg:"read_type" input in
  match b with
  | '\x77' -> Ok (Pack_type I16, input')
  | '\x78' -> Ok (Pack_type I8, input')
  | _ ->
    let* vt, input = read_valtype input in
    Ok (Val_type vt, input)

let read_field_type input =
  let* st, input = read_storage_type input in
  let* mut, input = read_mut input in
  Ok ((mut, st), input)

let read_comp_type ?b input =
  let* fcttype, input =
    match b with
    | Some b -> Ok (b, input)
    | None -> read_byte ~msg:"read_type" input
  in
  match fcttype with
  | '\x5E' ->
    let+ ft, input = read_field_type input in
    (Def_array_t ft, input)
  | '\x5F' ->
    let+ ftl, input =
      vector_no_id
        (fun input ->
          let+ ft, input = read_field_type input in
          ((None, ft), input) )
        input
    in
    (Def_struct_t ftl, input)
  | '\x60' ->
    let* params, input =
      vector_no_id
        (fun input ->
          let+ vt, input = read_valtype input in
          ((None, vt), input) )
        input
    in
    let+ results, input = read_valtypes input in
    (Def_func_t (params, results), input)
  | _ ->
    parse_fail "integer representation too long (read_type) %2x"
      (Char.code fcttype)

let read_sub_type ?b input =
  let* fcttype, input =
    match b with
    | Some b -> Ok (b, input)
    | None -> read_byte ~msg:"read_type" input
  in
  match fcttype with
  | '\x4F' ->
    let* ids, input = vector_no_id read_indice input in
    let+ ct, input = read_comp_type input in
    ({ final = true; ids; ct }, input)
  | '\x50' ->
    let* ids, input = vector_no_id read_indice input in
    let+ ct, input = read_comp_type input in
    ({ final = false; ids; ct }, input)
  | _ ->
    let+ ct, input = read_comp_type ~b:fcttype input in
    ({ final = true; ids = []; ct }, input)

let read_type _id input =
  let* fcttype, input = read_byte ~msg:"read_type" input in
  match fcttype with
  | '\x4E' ->
    let+ stl, input =
      vector_no_id
        (fun input ->
          let+ st, input = read_sub_type input in
          ((None, st), input) )
        input
    in
    (Typedef.RecType stl, input)
  | _ ->
    let+ st, input = read_sub_type ~b:fcttype input in
    (Typedef.SimpleType (None, st), input)

let read_global_type input =
  let* val_type, input = read_valtype input in
  let+ mut, input = read_mut input in
  ((mut, val_type), input)

let read_import input =
  let* modul, input = parse_utf8_name input in
  let* name, input = parse_utf8_name input in
  let* import_typeidx, input = read_byte ~msg:"read_import" input in
  match import_typeidx with
  | '\x00' ->
    let+ typeidx, input = read_U32 input in
    ((modul, name, Func typeidx), input)
  | '\x01' ->
    let* ref_type, input = read_reftype input in
    let+ limits, input = read_table_limits input in
    ((modul, name, Table (limits, ref_type, None)), input)
  | '\x02' ->
    let+ limits, input = read_memory_limits input in
    ((modul, name, Mem limits), input)
  | '\x03' ->
    let+ (mut, val_type), input = read_global_type input in
    ((modul, name, Global (mut, val_type)), input)
  | '\x04' ->
    let* input = check_zero_opcode ~msg:"read_import tag" input in
    let+ typeidx, input = read_U32 input in
    ((modul, name, Tag typeidx), input)
  | _c -> parse_fail "malformed import kind"

let read_table input =
  let* b1, input_after_b1 = read_S7 input in
  match b1 with
  | -0x40 -> begin
    let input = input_after_b1 in
    let* input = check_zero_opcode input in
    let* ref_type, input = read_reftype input in
    let* limits, input = read_table_limits input in
    let+ value, input =
      read_const
        [| { final = true
           ; ids = []
           ; ct = Def_func_t ([], [ Ref_type ref_type ])
           }
        |]
        input
    in
    ((limits, ref_type, Some value), input)
    end
  | _ ->
    let* ref_type, input = read_reftype input in
    let+ limits, input = read_table_limits input in
    ((limits, ref_type, None), input)

let read_memory input =
  let+ limits, input = read_memory_limits input in
  ((None, limits), input)

let read_global types input =
  let* typ, input = read_global_type input in
  let+ init, input = read_const types input in
  ({ Global.typ; init; id = None }, input)

let read_export input =
  let* name, input = read_bytes ~msg:"read_export 1" input in
  let name = string_of_char_list name in
  let* export_typeidx, input = read_byte ~msg:"read_export 2" input in
  let* () =
    match export_typeidx with
    | '\x00' .. '\x04' -> Ok ()
    | _ -> parse_fail "malformed export kind"
  in
  let+ id, input = read_U32 input in
  ((export_typeidx, { Export.id; name }), input)

let read_elem_active types input =
  let* index, input = read_indice input in
  let+ offset, input = read_const types input in
  (Elem.Mode.Active (index, offset), input)

let read_elem_active_zero types input =
  let+ offset, input = read_const types input in
  (Elem.Mode.Active (0, offset), input)

let read_elem_index input =
  let+ index, input = read_indice input in
  ([ Simple (Ref (Func index)) ], input)

let read_elem_kind input =
  let msg = "malformed element kind" in
  match read_byte ~msg input with
  | Ok ('\x00', input) ->
    Ok (((Text.Null : Text.nullable), Binary.Func_ht), input)
  | Ok (c, _input) ->
    parse_fail "%s (expected 0x00 but got %s)" msg (Char.escaped c)
  | Error _ as e -> e

let read_element types input =
  let* i, input = read_U32 input in
  let id = None in
  match i with
  | 0 ->
    let* mode, input = read_elem_active_zero types input in
    let+ init, input = vector_no_id read_elem_index input in
    let init = List.map Annotated.dummy_deep init in
    let typ = (Text.No_null, Binary.Func_ht) in
    ({ Elem.id; typ; init; mode; explicit_typ = true }, input)
  | 1 ->
    let mode = Elem.Mode.Passive in
    let* typ, input = read_elem_kind input in
    let+ init, input = vector_no_id read_elem_index input in
    let init = List.map Annotated.dummy_deep init in
    ({ Elem.id; typ; init; mode; explicit_typ = false }, input)
  | 2 ->
    let* mode, input = read_elem_active types input in
    let* typ, input = read_elem_kind input in
    let+ init, input = vector_no_id read_elem_index input in
    let init = List.map Annotated.dummy_deep init in
    ({ Elem.id; typ; init; mode; explicit_typ = false }, input)
  | 3 ->
    let mode = Elem.Mode.Declarative in
    let* typ, input = read_elem_kind input in
    let+ init, input = vector_no_id read_elem_index input in
    let init = List.map Annotated.dummy_deep init in
    ({ Elem.id; typ; init; mode; explicit_typ = false }, input)
  | 4 ->
    let* mode, input = read_elem_active_zero types input in
    let+ init, input = vector_no_id (read_const types) input in
    let typ = ((Text.Null : Text.nullable), Binary.Func_ht) in
    ({ Elem.id; typ; init; mode; explicit_typ = true }, input)
  | 5 ->
    let mode = Elem.Mode.Passive in
    let* typ, input = read_reftype input in
    let+ init, input = vector_no_id (read_const types) input in
    ({ Elem.id; typ; init; mode; explicit_typ = true }, input)
  | 6 ->
    let* mode, input = read_elem_active types input in
    let* typ, input = read_reftype input in
    let+ init, input = vector_no_id (read_const types) input in
    ({ Elem.id; typ; init; mode; explicit_typ = true }, input)
  | 7 ->
    let mode = Elem.Mode.Declarative in
    let* typ, input = read_reftype input in
    let+ init, input = vector_no_id (read_const types) input in
    ({ Elem.id; typ; init; mode; explicit_typ = true }, input)
  | i -> parse_fail "malformed elements segment kind: %d" i

let read_local input =
  let* n, input = read_U32 input in
  let+ t, input = read_valtype input in
  ((n, t), input)

let read_locals input =
  let* nts, input = vector_no_id read_local input in
  let ns =
    List.map (fun (n, _t) -> Concrete_i64.extend_i32_u @@ Int32.of_int n) nts
  in
  let+ () =
    if not @@ Int64.lt_u (List.fold_left Int64.add 0L ns) 0x1_0000_0000L then
      parse_fail "too many locals"
    else Ok ()
  in
  let locals = List.map (fun (n, t) -> List.init n (fun _i -> (None, t))) nts in
  let locals = List.flatten locals in
  (locals, input)

let read_code types input =
  let* size, input = read_U32 input in
  let* code_input = Input.sub_prefix size input in
  let* next_input = Input.sub_suffix size input in
  let* locals, code_input = read_locals code_input in
  let* code, code_input = read_expr types code_input in
  let* () =
    if Input.size code_input = 0 && Input.size next_input = 0 then
      parse_fail "unexpected end of section or function"
    else Ok ()
  in
  let* code_input = check_end_opcode code_input in
  if Input.size code_input > 0 then
    parse_fail "unexpected end of section or function"
  else Ok ((locals, code), next_input)

(* TODO: merge Elem and Data modes ? *)
let read_data_active types input =
  let* index, input = read_indice input in
  let+ offset, input = read_const types input in
  (Data.Mode.Active (index, offset), input)

let read_data_active_zero types input =
  let+ offset, input = read_const types input in
  (Data.Mode.Active (0, offset), input)

let read_data types input =
  let* i, input = read_U32 input in
  let id = None in
  match i with
  | 0 ->
    let* mode, input = read_data_active_zero types input in
    let+ init, input =
      read_bytes ~msg:"unexpected end of section or function (read_data 0)"
        input
    in
    let init = string_of_char_list init in
    ({ Data.id; init; mode }, input)
  | 1 ->
    let mode = Data.Mode.Passive in
    let+ init, input =
      read_bytes ~msg:"unexpected end of section or function (read_data 1)"
        input
    in
    let init = string_of_char_list init in
    ({ Data.id; init; mode }, input)
  | 2 ->
    let* mode, input = read_data_active types input in
    let+ init, input =
      read_bytes ~msg:"unexpected end of section or function (read_data 2)"
        input
    in
    let init = string_of_char_list init in
    ({ Data.id; init; mode }, input)
  | i -> parse_fail "malformed data segment kind %d" i

let read_tag input =
  let* input = check_zero_opcode ~msg:"read_tag" input in
  let+ typeidx, input = read_U32 input in
  (typeidx, input)

let parse_many_custom_section input =
  let rec aux acc input =
    let* custom_section, input = section_custom input in
    match custom_section with
    | None -> Ok (List.rev acc, input)
    | Some _ as custom_section -> aux (custom_section :: acc) input
  in
  aux [] input

let sections_iterate (input : Input.t) =
  (* Custom *)
  let* custom_sections, input = parse_many_custom_section input in

  (* Type *)
  let* type_defs, input =
    section_parse input ~expected_id:'\x01' [] (vector read_type)
  in
  let type_defs = Array.of_list type_defs in
  let types =
    let types =
      Array.fold_left
        (fun acc ty ->
          match ty with
          | Typedef.SimpleType (_, st) -> st :: acc
          | Typedef.RecType stl ->
            List.fold_left (fun acc (_, st) -> st :: acc) acc stl )
        [] type_defs
    in
    Array.of_list (List.rev types)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Imports *)
  let* import_section, input =
    section_parse input ~expected_id:'\x02' [] (vector_no_id read_import)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Function *)
  let* function_section, input =
    section_parse input ~expected_id:'\x03' [] (vector_no_id read_U32)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Tables *)
  let* table_section, input =
    section_parse input ~expected_id:'\x04' [] (vector_no_id read_table)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Memory *)
  let* memory_section, input =
    section_parse input ~expected_id:'\x05' []
      (vector_no_id (fun input -> read_memory input))
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  let* tag_section, input =
    section_parse input ~expected_id:'\x0D' [] (vector_no_id read_tag)
  in

  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Globals *)
  let* global_section, input =
    section_parse input ~expected_id:'\x06' []
      (vector_no_id (read_global types))
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Exports *)
  let* export_section, input =
    section_parse input ~expected_id:'\x07' [] (vector_no_id read_export)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Start *)
  let* start_section, input =
    section_parse input ~expected_id:'\x08' None @@ fun input ->
    let+ idx_start_func, input = read_U32 input in
    (Some idx_start_func, input)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Elements *)
  let* element_section, input =
    section_parse input ~expected_id:'\x09' []
    @@ vector_no_id (read_element types)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Data_count *)
  let* data_count_section, input =
    section_parse input ~expected_id:'\x0C' None @@ fun input ->
    let+ i, input = read_U32 input in
    (Some i, input)
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Code *)
  let* code_section, input =
    section_parse input ~expected_id:'\x0A' [] (vector_no_id (read_code types))
  in

  let* () =
    if List.compare_lengths function_section code_section <> 0 then
      parse_fail "function and code section have inconsistent lengths"
    else Ok ()
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  (* Data *)
  let+ data, input =
    section_parse input ~expected_id:'\x0B' [] (vector_no_id (read_data types))
  in

  (* Data *)
  let data = Array.of_list data in

  let* () =
    match (Array.length data, data_count_section) with
    | 0, None -> Ok ()
    | _data_len, None ->
      let code_use_dataidx = ref false in
      let f_iter = function
        | Simple (Data (Drop _)) | Simple (Memory (Init _)) ->
          code_use_dataidx := true
        | _ -> ()
      in
      let expr =
        Annotated.dummy
        @@ List.concat_map (fun (_, e) -> e.Annotated.raw) code_section
      in
      iter_expr f_iter expr;
      if !code_use_dataidx then parse_fail "data count section required"
      else Ok ()
    | data_len, Some data_count when data_len = data_count -> Ok ()
    | _ -> parse_fail "data count and data section have inconsistent lengths"
  in

  (* Custom *)
  let* custom_sections', input = parse_many_custom_section input in
  let custom_sections = custom_sections @ custom_sections' in

  let* () =
    if not @@ Input.is_empty input then parse_fail "malformed section id"
    else Ok ()
  in

  (* Memories *)
  let mem =
    let local = List.map (fun mem -> Origin.Local mem) memory_section in
    let imported =
      List.filter_map
        (function
          | modul_name, name, Mem typ ->
            Option.some
            @@ Origin.imported ~modul_name ~name ~assigned_name:None ~typ
          | _not_a_memory_import -> None )
        import_section
    in
    Array.of_list (imported @ local)
  in

  (* Globals *)
  let global =
    let local = List.map (fun g -> Origin.Local g) global_section in
    let imported =
      List.filter_map
        (function
          | modul_name, name, Global (mut, typ) ->
            Option.some
            @@ Origin.imported ~modul_name ~name ~assigned_name:None
                 ~typ:(mut, typ)
          | _not_a_global_import -> None )
        import_section
    in
    Array.of_list (imported @ local)
  in

  (* Functions *)
  let* func =
    let* local =
      list_map
        (fun (typeidx, (locals, body)) ->
          let+ type_f = block_type_of_type_idx types typeidx in
          Origin.Local { Func.type_f; locals; body; id = None } )
        (List.combine function_section code_section)
    in
    let+ imported =
      list_concat_map
        (function
          | modul_name, name, Func idx ->
            let+ typ = block_type_of_type_idx types idx in
            [ Origin.imported ~modul_name ~name ~assigned_name:None ~typ ]
          | _not_a_function_import -> Ok [] )
        import_section
    in
    Array.of_list (imported @ local)
  in

  (* Tables *)
  let table =
    let local =
      List.map
        (fun (limits, ref_type, init) ->
          Origin.Local Table.{ id = None; typ = (limits, ref_type); init } )
        table_section
    in
    let imported =
      List.filter_map
        (function
          | modul_name, name, Table (limits, ref_type, _) ->
            let typ = (limits, ref_type) in
            Option.some
            @@ Origin.imported ~modul_name ~name ~assigned_name:None ~typ
          | _not_a_table_import -> None )
        import_section
    in
    Array.of_list (imported @ local)
  in

  (* Elems *)
  let elem = Array.of_list element_section in

  (* Tags *)
  let* tag =
    let* local =
      list_map
        (fun typeidx ->
          let+ typ = block_type_of_type_idx types typeidx in
          Origin.Local { Tag.typ; id = None } )
        tag_section
    in
    let+ imported =
      list_concat_map
        (function
          | modul_name, name, Tag idx ->
            let+ typ = block_type_of_type_idx types idx in
            [ Origin.imported ~modul_name ~name ~assigned_name:None ~typ ]
          | _ -> Ok [] )
        import_section
    in
    Array.of_list (imported @ local)
  in

  (* Exports *)
  (* We use an intermediate stack because the values are in reverse order *)
  let module Stack = Stdlib.Stack in
  let global_exports = Stack.create () in
  let mem_exports = Stack.create () in
  let table_exports = Stack.create () in
  let func_exports = Stack.create () in
  let tag_exports = Stack.create () in
  List.iter
    (fun (export_typeidx, export) ->
      match export_typeidx with
      | '\x00' -> Stack.push export func_exports
      | '\x01' -> Stack.push export table_exports
      | '\x02' -> Stack.push export mem_exports
      | '\x03' -> Stack.push export global_exports
      | '\x04' -> Stack.push export tag_exports
      | _ -> (* checked by [read_export] *) assert false )
    export_section;
  let stack_to_array s =
    Array.init (Stack.length s) (fun _i ->
      match Stack.pop_opt s with Some v -> v | None -> assert false )
  in
  let exports =
    { Module.Exports.func = stack_to_array func_exports
    ; table = stack_to_array table_exports
    ; mem = stack_to_array mem_exports
    ; global = stack_to_array global_exports
    ; tag = stack_to_array tag_exports
    }
  in

  (* Custom *)
  let custom =
    List.filter_map
      (Option.map (fun x -> Custom.Uninterpreted x))
      custom_sections
  in

  Ok
    { Module.id = None
    ; type_defs
    ; types
    ; global
    ; mem
    ; elem
    ; func
    ; table
    ; start = start_section
    ; data
    ; tag
    ; exports
    ; custom
    }

let from_string content =
  let* () = magic_check content in
  let* () = version_check content in
  let* input = Input.of_string content |> Input.sub_suffix 8 in
  let* m = sections_iterate input in
  m

let from_channel chan =
  let content = In_channel.input_all chan in
  from_string content

let from_file (filename : Fpath.t) =
  let* res =
    Bos.OS.File.with_ic filename (fun chan () -> from_channel chan) ()
  in
  res
