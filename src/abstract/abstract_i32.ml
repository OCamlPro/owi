(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

type t = Abstract_domain.binary

let size = Units.In_bits.s32

let pp ctx = Abstract_domain.binary_pretty ctx ~size

let[@inline] of_binary x = x

let[@inline] to_binary x = x

let unknown ctx = Abstract_domain.binary_unknown ~size ctx

let eq ctx i1 i2 = Abstract_domain.Binary_Forward.beq ~size ctx i1 i2

let ne ctx i1 i2 = Abstract_boolean.not ctx (eq ctx i1 i2)

let of_boolean ctx boolean =
  Abstract_domain.Binary_Forward.bofbool ~size ctx boolean

let to_boolean ctx x =
  let zero = Abstract_domain.Binary_Forward.biconst ~size ~k:Z.zero ctx in
  let b = Abstract_domain.Binary_Forward.beq ~size ctx x zero in
  Abstract_boolean.not ctx b

let of_int32 ctx i =
  Abstract_domain.Binary_Forward.biconst ~size ~k:(Z.of_int32_unsigned i) ctx

let of_int ctx i =
  Abstract_domain.Binary_Forward.biconst ~size ~k:(Z.of_int i) ctx

let zero ctx = Abstract_domain.Binary_Forward.biconst ~size ~k:Z.zero ctx

let eqz ctx i = eq ctx (zero ctx) i

(* TODO: proper handling of overflow *)

let add ctx x1 x2 =
  let flags = Operator.Flags.Biadd.no_overflow in
  Abstract_domain.Binary_Forward.biadd ~flags ~size ctx x1 x2

let sub ctx x1 x2 =
  let flags = Operator.Flags.Bisub.no_overflow in
  Abstract_domain.Binary_Forward.bisub ~flags ~size ctx x1 x2

let mul ctx x1 x2 =
  let flags = Operator.Flags.Bimul.pack ~nsw:false ~nuw:false in
  Abstract_domain.Binary_Forward.bimul ~flags ~size ctx x1 x2

let div_s = Abstract_domain.Binary_Forward.bisdiv ~size

let div_u ctx x1 x2 = Abstract_domain.Binary_Forward.biudiv ~size ctx x1 x2

let rem_s ctx x1 x2 = Abstract_domain.Binary_Forward.bismod ~size ctx x1 x2

let rem_u ctx x1 x2 = Abstract_domain.Binary_Forward.biumod ~size ctx x1 x2

let and_ ctx x1 x2 = Abstract_domain.Binary_Forward.band ~size ctx x1 x2

let or_ ctx x1 x2 = Abstract_domain.Binary_Forward.bor ~size ctx x1 x2

let xor ctx x1 x2 = Abstract_domain.Binary_Forward.bxor ctx ~size x1 x2

let le_s ctx x1 x2 = Abstract_domain.Binary_Forward.bisle ~size ctx x1 x2

let le_u ctx x1 x2 = Abstract_domain.Binary_Forward.biule ~size ctx x1 x2

let ge_s ctx x1 x2 = le_s ctx x2 x1

let ge_u ctx x1 x2 = le_u ctx x2 x1

let lt_s ctx x1 x2 = Abstract_boolean.not ctx (ge_s ctx x1 x2)

let lt_u ctx x1 x2 = Abstract_boolean.not ctx (ge_u ctx x1 x2)

let gt_s ctx x1 x2 = lt_s ctx x2 x1

let gt_u ctx x1 x2 = lt_u ctx x2 x1

let shl ctx x1 x2 =
  (* We use a mask to ensure x2 is within [0, 31] as we should be doing modulo 32 of the size as per official specs. *)
  (* TODO : test how expensive they are globally, add a check before doing them if too expensive *)
  let mask = of_int32 ctx 31l in
  let x2 = and_ ctx x2 mask in
  let flags = Operator.Flags.Bshl.pack ~nsw:false ~nuw:false in
  Abstract_domain.Binary_Forward.bshl ~flags ~size ctx x1 x2

let extend_s ctx n x =
  let n = Units.In_bits.of_int n in
  let value =
    Abstract_domain.Binary_Forward.bextract ~index:Units.In_bits.zero ~size:n
      ~oldsize:size ctx x
  in
  Abstract_domain.Binary_Forward.bsext ~size ~oldsize:n ctx value

let wrap_i64 ctx x =
  Abstract_domain.Binary_Forward.bextract ~index:Units.In_bits.zero
    ~size:Units.In_bits.s32 ~oldsize:(Units.In_bits.of_int 64) ctx x

let get_singleton_int ctx x =
  let query = Abstract_domain.Query.binary ~size ctx x in
  match Abstract_domain.Query.Binary_Lattice.is_singleton ~size query with
  | Some z -> Z.to_int z
  | None -> assert false

let fold_unsigned ctx x ~max acc f =
  let lattice = Abstract_domain.Query.binary ~size ctx x in
  Abstract_domain.Query.Binary_Lattice.fold_crop_unsigned ~size lattice
    ~inf:Z.zero ~sup:(Z.of_int max) acc f
