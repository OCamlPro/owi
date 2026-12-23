(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

type t =
  { abs_state : Abstract_state.t
  ; env : Env.Abstract.t
  }

let pp ppf { abs_state; _ } = Fmt.pf ppf "%a" Abstract_state.pp abs_state

module Context = Abstract_domain.Context
module Value = Abstract_value

let gen_new_value ~widens a b state_a state_b
  (Context.Result (inc, intup, cont)) (f : Value.t -> 'container -> 'container)
    =
  let size = Value.size_of a in
  (* inc : whether the new value is included in the old one
   * intup : symbolic repr of all variabls that will be created simultaneously
   * cont : continuation function
   *)
  let (Context.Result (inc, in_tup, local_cont)) =
    Abstract_domain.serialize_binary ~size ~widens state_a.abs_state.ctx
      (Value.to_binary a) state_b.abs_state.ctx (Value.to_binary b) (inc, intup)
  in
  let cont ctx out_tuple =
    let value, out_tuple = local_cont ctx out_tuple in
    let container, out_tuple = cont ctx out_tuple in
    let b =
      match (a, b) with
      | I32 _, I32 _ -> Value.I32 (Abstract_i32.of_binary value)
      | I64 _, I64 _ -> I64 (Abstract_i64.of_binary value)
      | F32 _, F32 _ -> F32 (Abstract_f32.of_binary value)
      | F64 _, F64 _ -> F64 (Abstract_f64.of_binary value)
      | V128 _, V128 _ -> V128 (Abstract_v128.of_binary value)
      | Ref (Func _), Ref (Func _) ->
        Ref (Abstract_ref.func (Abstract_i32.of_binary value))
      | Ref (I31 _), Ref (I31 _) ->
        Ref (Abstract_ref.func (Abstract_i32.of_binary value))
      | Ref _, Ref _ -> assert false
      | _ -> assert false
    in
    (f b container, out_tuple)
  in
  Context.Result (inc, in_tup, cont)

let serialize ~widens : t -> t -> t Context.result =
 fun state_a state_b ->
  let rec serialize_stack lhs rhs acc_res =
    match (lhs, rhs) with
    | [], [] -> acc_res
    | [], _ :: _ | _ :: _, [] ->
      Fmt.failwith "join on stacks of different sizes"
    | v1 :: rest_a, v2 :: rest_b -> begin
      let r = gen_new_value ~widens v1 v2 state_a state_b acc_res List.cons in
      serialize_stack rest_a rest_b r
      end
  in
  let (Context.Result (included, in_tuple, locals_continue)) =
    Abstract_locals.fold_on_nonequal_union
      begin fun k a b res ->
        let size =
          (* a and b should have the same size *)
          match a with
          | Some v -> Value.size_of v
          | None -> assert false
        in
        let a =
          Option.value a ~default:(Value.top size state_a.abs_state.ctx)
        in
        let b =
          Option.value b ~default:(Value.top size state_b.abs_state.ctx)
        in
        let f = Abstract_locals.add k in
        gen_new_value ~widens a b state_a state_b res f
      end
      state_a.abs_state.locals state_b.abs_state.locals
      (Context.Result
         ( true
         , Context.Phi_args.empty ()
         , fun _ctx out -> (state_a.abs_state.locals, out) ) )
  in

  let (Context.Result (included, in_tuple, globals_continue)) =
    Env.Abstract.fold_globals2
      (fun k a b res ->
        let f = fun v env -> Env.Abstract.set_global ~env k v in
        gen_new_value ~widens a b state_a state_b res f )
      state_a.env state_b.env
      (Context.Result (included, in_tuple, fun _ctx out -> (state_a.env, out)))
  in
  Log.debug (fun m ->
    let pp_locals ctx = Abstract_locals.pp (Value.pp_with_ctx ctx) in
    m "serializing locals (%s) : @\n first : %a @\n second : %a"
      (if widens then "widen" else "join")
      (pp_locals state_a.abs_state.ctx)
      state_a.abs_state.locals
      (pp_locals state_b.abs_state.ctx)
      state_b.abs_state.locals );

  Log.debug (fun m ->
    m "serializing stacks (%s) : @\n first : %a @\n second : %a"
      (if widens then "widen" else "join")
      (Abstract_stack.pp state_a.abs_state.ctx)
      state_a.abs_state.stack
      (Abstract_stack.pp state_b.abs_state.ctx)
      state_b.abs_state.stack );

  let (Context.Result (inc, in_tup, stack_continue)) =
    serialize_stack state_a.abs_state.stack state_b.abs_state.stack
      (Context.Result (included, in_tuple, fun _ctx out -> ([], out)))
  in
  let cont ctx out =
    let stack, out = stack_continue ctx out in
    let env, out = globals_continue ctx out in
    let locals, out = locals_continue ctx out in
    let abs_state =
      { state_a.abs_state with ctx; stack = List.rev stack; locals }
    in
    let state : t = { abs_state; env } in
    (state, out)
  in
  Context.Result (inc, in_tup, cont)

let join state_a state_b =
  let (Context.Result (_inc, in_tuple, continue)) =
    serialize ~widens:false state_a state_b
  in
  let ctx, out =
    Abstract_domain.typed_nondet2 state_a.abs_state.ctx state_b.abs_state.ctx
      in_tuple
  in
  fst @@ continue ctx out

let join_opt state_a state_b =
  match (state_a, state_b) with
  | Some state_a, Some state_b -> Some (join state_a state_b)
  | None, Some state | Some state, None -> Some state
  | None, None -> None

let join_value v1 v2 state =
  let init_res =
    Abstract_domain.Context.Result
      ( true
      , Abstract_domain.Context.Phi_args.empty ()
      , fun _ctx out -> (v1, out) )
  in
  let (Abstract_domain.Context.Result (_inc, intup, cont)) =
    gen_new_value ~widens:false v1 v2 state state init_res Fun.const
  in
  let out = Abstract_domain.nondet_same_context state.abs_state.ctx intup in
  fst @@ cont state.abs_state.ctx out
