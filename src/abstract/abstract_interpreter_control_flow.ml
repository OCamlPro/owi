(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

module State = Abstract_interpreter_state
module Stack = Abstract_stack
module JumpMap = Abstract_jump_map
module Value = Abstract_value
module Trace = Abstract_trace
module Context = Abstract_domain.Context
module Env = Env.Abstract
module Table = Abstract_table
module Ref = Abstract_ref

let max_recursive_calls = 10

exception RecursiveFunctionCall

let gen_new_value ~widens a b state_a state_b
  (Context.Result (inc, intup, cont)) (f : Value.t -> 'container -> 'container)
    =
  let size = Value.size_of a in
  (* inc : whether the new value is included in the old one
   * intup : symbolic repr of all variabls that will be created simultaneously
   * cont : continuation function
   *)
  let (Context.Result (inc, in_tup, local_cont)) =
    Abstract_domain.serialize_binary ~size ~widens state_a.State.abs_state.ctx
      (Value.to_binary a) state_b.State.abs_state.ctx (Value.to_binary b)
      (inc, intup)
  in
  let cont ctx out_tuple =
    let value, out_tuple = local_cont ctx out_tuple in
    let container, out_tuple = cont ctx out_tuple in
    let b =
      match (a, b) with
      | Value.I32 _, Value.I32 _ -> Value.I32 (Abstract_i32.of_binary value)
      | Value.I64 _, Value.I64 _ -> Value.I64 (Abstract_i64.of_binary value)
      | Value.F32 _, Value.F32 _ -> Value.F32 (Abstract_f32.of_binary value)
      | Value.F64 _, Value.F64 _ -> Value.F64 (Abstract_f64.of_binary value)
      | Value.V128 _ , Value.V128 _ -> Value.V128 (Abstract_v128.of_binary value)
      | _ -> assert false
    in
    (f b container, out_tuple)
  in
  Context.Result (inc, in_tup, cont)

let serialize ~widens : State.t -> State.t -> State.t Context.result =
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
  (* TODO: fixme
  let (Context.Result (included, in_tuple, globals_continue)) =
    Abstract_globals.fold_on_nonequal_union
      begin fun k v1 v2 res ->
        let size =
          match v1 with Some v -> Value.size_of v | None -> assert false
        in
        let v1 = Option.value v1 ~default:(Value.top size state_a.ctx) in
        let v2 = Option.value v2 ~default:(Value.top size state_b.ctx) in
        let f = Abstract_globals.add k in
        gen_new_value ~widens v1 v2 state_a state_b res f
      end
      state_a.env.globals state_b.env.globals
      (Context.Result
         (included, in_tuple, fun _ctx out -> (state_a.globals, out)) )
  in
  *)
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
      (Stack.pp state_a.abs_state.ctx)
      state_a.abs_state.stack
      (Stack.pp state_b.abs_state.ctx)
      state_b.abs_state.stack );

  let (Context.Result (inc, in_tup, stack_continue)) =
    serialize_stack state_a.abs_state.stack state_b.abs_state.stack
      (Context.Result (included, in_tuple, fun _ctx out -> ([], out)))
  in
  let cont ctx out =
    let stack, out = stack_continue ctx out in
    (*
    let globals, out = globals_continue ctx out in
  *)
    let locals, out = locals_continue ctx out in
    let abs_state_a =
      { state_a.abs_state with ctx; stack = List.rev stack; locals }
    in
    ({ state_a with abs_state = abs_state_a }, out)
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

let join_X (state_a, jt_a) (state_b, jt_b) =
  let jt = JumpMap.append jt_a jt_b in
  match (state_a, state_b) with
  | Some state_a, Some state_b ->
    let state = join state_a state_b in
    (Some state, jt)
  | Some state, None | None, Some state -> (Some state, jt)
  | _, _ -> assert false

let join_jts stack_size = function
  | None -> None
  | Some jts -> (
    match jts with
    | [] -> None
    | (h : State.t) :: t ->
      let abs_state =
        let h_stack = Stack.keep h.abs_state.stack stack_size in
        let h_abs_state = { h.abs_state with stack = h_stack } in
        List.fold_left
          (fun acc (state : State.t) ->
            let stack = Stack.keep state.abs_state.stack stack_size in
            let abs_state = { state.abs_state with stack } in
            let state = { state with abs_state } in
            join acc state )
          { h with abs_state = h_abs_state }
          t
      in
      Some abs_state )

let widen widening_id state_a state_b =
  let (Context.Result (included, in_tuple, continue)) =
    serialize ~widens:true state_a state_b
  in
  let ctx, included, out =
    Abstract_domain.widened_fixpoint_step ~widening_id
      ~previous:state_a.abs_state.ctx ~next:state_b.abs_state.ctx
      (included, in_tuple)
  in
  (* TODO find out why is the out tuple ignored *)
  let state, _out_tuple = continue ctx out in
  let abs_state = { state.abs_state with ctx } in
  ({ state with abs_state }, included)

let exec_extern_func ({ stack; _ } : Abstract_state.t)
  (f : Abstract_extern.Func.t) =
  Log.debug (fun m -> m "executing extern func");
  let open Abstract_extern.Func in
  let pop_arg (type ty) stack (arg : ty Abstract_extern.Func.telt) :
    ty * Stack.t =
    match arg with
    | I32 -> Stack.pop_i32 stack
    | I64 -> Stack.pop_i64 stack
    | F32 -> Stack.pop_f32 stack
    | F64 -> Stack.pop_f64 stack
    | V128 -> Stack.pop_v128 stack
    | Externref _ety ->
      (* TODO: handle when we start thinking about refs *)
      assert false
  in
  let rec split_args : type f r.
    Stack.t -> (f, r) Abstract_extern.Func.atype -> Stack.t * Stack.t =
   fun stack ty ->
    let[@local] split_one_arg args =
      let elt, stack = Stack.pop stack in
      let elts, stack = split_args stack args in
      (elt :: elts, stack)
    in
    match ty with
    | Mem (_, args) -> split_args stack args
    | Arg (_, args) -> split_one_arg args
    | UArg args -> split_args stack args
    | Res -> ([], stack)
  in
  let rec apply : type f r.
    Stack.t -> (f, r) Abstract_extern.Func.atype -> f -> r =
   fun stack ty f ->
    match ty with
    | Mem (_memid, _args) ->
      (* TODO: Handle correctly *)
      assert false
    | Arg (arg, args) ->
      let v, stack = pop_arg stack arg in
      apply stack args (f v)
    | UArg args -> apply stack args (f ())
    | Res -> f
  in
  let (Abstract_extern.Func.Extern_func (Func (atype, rtype), func)) = f in
  let args, stack = split_args stack atype in
  let open Abstract_monad in
  let+ r = apply (List.rev args) atype func in
  let push_val (type ty) (arg : ty Abstract_extern.Func.telt) (v : ty) stack =
    match arg with
    | I32 -> Stack.push_i32 stack v
    | I64 -> Stack.push_i64 stack v
    | F32 -> Stack.push_f32 stack v
    | F64 -> Stack.push_f64 stack v
    | V128 -> Stack.push_v128 stack v
    | Externref _ty ->
      (* TODO: handle when we start thinking about refs *)
      assert false
  in
  match (rtype, r) with
  | R0, () -> stack
  | R1 t1, v1 -> push_val t1 v1 stack
  | R2 (t1, t2), (v1, v2) -> push_val t1 v1 stack |> push_val t2 v2
  | R3 (t1, t2, t3), (v1, v2, v3) ->
    push_val t1 v1 stack |> push_val t2 v2 |> push_val t3 v3
  | R4 (t1, t2, t3, t4), (v1, v2, v3, v4) ->
    push_val t1 v1 stack |> push_val t2 v2 |> push_val t3 v3 |> push_val t4 v4

let get_func_type (f : Abstract_extern.Func.t Kind.func) =
  match f with
  | Wasm func -> func.type_f
  | Extern func -> (None, Abstract_extern.Func.to_func_type func)

module DenotFixpoint (S : module type of Abstract_interpreter_simple) = struct
  let rec eval_expr :
    State.t -> Binary.expr Annotated.t -> State.t option * JumpMap.t =
   fun state expr ->
    let rec loop (state : State.t) jt (expr : Binary.expr) =
      match expr with
      | [] -> (Some state, jt)
      | instr :: instrs -> (
        let new_state, new_jt = eval_instr state instr in
        let new_jt = JumpMap.append jt new_jt in
        Trace.trace_wasm_jt ~jm:new_jt;
        Log.debug (fun m ->
          m "jt after (%a) :  %a"
            (Binary.pp_instr ~short:true)
            instr.raw JumpMap.pp new_jt );
        match new_state with
        | None -> (None, new_jt)
        | Some state -> loop state new_jt instrs )
    in
    loop state JumpMap.empty expr.raw

  and eval_vfunc (state : State.t) (func : Abstract_extern.Func.t Kind.func)
    call_idx instr =
    begin match func with
    | Wasm func ->
      Log.info (fun m ->
        m "calling func  : func %s" (Option.value func.id ~default:"anonymous") );
      eval_func state call_idx func instr
    | Extern func ->
      let stack = exec_extern_func state.abs_state func in
      let res =
        match Abstract_monad.run stack state.abs_state with
        | None -> None
        | Some (stack, abs_state) ->
          let abs_state = { abs_state with stack } in
          Some { state with abs_state }
      in
      Trace.record_wasm_step Step res instr;
      res
    end

  and eval_func ({ abs_state; _ } as state : State.t) idx (func : Binary.Func.t)
    instr : State.t option =
    let nb_recursive_calls =
      List.fold_left
        (fun acc call_frame -> acc + if call_frame = idx then 1 else 0)
        0 abs_state.call_stack
    in
    if nb_recursive_calls > max_recursive_calls then raise RecursiveFunctionCall;
    let (None | Some _), (param_type, result_type) = func.type_f in
    Log.debug (fun m ->
      m "params: %a, result: %a"
        Fmt.(list ~sep:comma Binary.pp_val_type)
        (List.map (fun (_, vt) -> vt) param_type)
        Fmt.(list ~sep:comma Binary.pp_val_type)
        result_type );
    let args, caller_popped_stack =
      Stack.pop_n abs_state.stack (List.length param_type)
    in
    let init_value : Binary.val_type -> Value.t = function
      | Num_type I32 -> I32 (Abstract_i32.zero abs_state.ctx)
      | Num_type I64 -> I64 (Abstract_i64.zero abs_state.ctx)
      | Num_type F32 -> F32 (Abstract_f32.unknown abs_state.ctx)
      | Num_type F64 -> F64 (Abstract_f64.unknown abs_state.ctx)
      | _ -> assert false
    in

    let locals =
      List.rev args @ List.map (fun (_str_opt, vt) -> init_value vt) func.locals
      |> List.mapi (fun i x -> (i, x))
      |> Abstract_locals.of_list
    in
    Log.debug (fun m ->
      m "before call (%a): caller state : %a"
        (Fmt.option ~none:(Fmt.any "$") Fmt.string)
        func.id State.pp state );
    let call_stack = idx :: abs_state.call_stack in
    let fn_abs_state =
      { abs_state with stack = []; func_rt = result_type; locals; call_stack }
    in
    let fn_state : State.t = { abs_state = fn_abs_state; env = state.env } in
    Trace.record_wasm_step Block_start (Some fn_state) instr;
    let fn_end_state, jt = eval_expr fn_state func.body in
    Trace.trace_wasm_step Block_end fn_end_state instr;
    (* The stack given to the function is empty so the returned stack should only contain the results *)
    let fn_end_stack_size = List.length fn_state.abs_state.func_rt in
    let jumps_ret = join_jts fn_end_stack_size (JumpMap.find_opt Ret jt) in
    let jumps_br0 = join_jts fn_end_stack_size (JumpMap.find_opt (I 0) jt) in
    let fn_end_state = join_opt fn_end_state jumps_ret |> join_opt jumps_br0 in
    match fn_end_state with
    | Some fn_end_state ->
      Log.debug (fun m ->
        m "after call(%a): callee state : %a@."
          (Fmt.option ~none:(Fmt.any "$") Fmt.string)
          func.id State.pp fn_end_state );
      let stack =
        caller_popped_stack
        @ Stack.keep fn_end_state.abs_state.stack fn_end_stack_size
      in
      let call_stack =
        match fn_end_state.abs_state.call_stack with
        | [] -> assert false
        | _ :: t -> t
      in
      let abs_state =
        { fn_state.abs_state with
          stack
        ; locals = abs_state.locals
        ; ctx = fn_end_state.abs_state.ctx
        ; call_stack
        }
      in
      Some { fn_end_state with abs_state }
    | None ->
      Log.debug (fun m -> m "abstract state : None @.");
      None

  and call_ref (state : State.t) _type_i instr =
    begin
      let fun_ref, stack = Stack.pop_as_ref state.abs_state.stack in
      let state = { state with abs_state = { state.abs_state with stack } } in
      match Value.Ref.get_func fun_ref with
      | Null ->
        (* TODO : alarm *)
        Log.warn (fun m -> m "call_ref on null");
        None
      | Type_mismatch ->
        (* TODO : alarm *)
        Log.warn (fun m -> m "call_ref with type mismatch");
        None
      | Ref_value fun_id ->
        let lattice = Abstract_domain.Query.enum state.abs_state.ctx fun_id in
        Abstract_domain.Query.Enum_Lattice.fold_on_cases lattice None
          (fun enum_case acc_state ->
          let func = Env.get_func ~env:state.env enum_case in
          let next_state = eval_vfunc state func enum_case instr in
          join_opt next_state acc_state )
    end

  and call_indirect ~(env : Env.t) (state : State.t) instr
    (tbl_i, ((call_type_idx, typ_i) : Binary.block_type)) =
    let fun_i, stack = Stack.pop_i32 state.abs_state.stack in
    let state = { state with abs_state = { state.abs_state with stack } } in
    let t = Env.get_table ~env tbl_i in
    let _null, ref_kind = Table.typ t in
    match ref_kind with
    | Func_ht | TypeUse _ ->
      let size = Table.size t |> Z.of_int in
      let query =
        Abstract_domain.Query.binary ~size:Value.Size.b32 state.abs_state.ctx
          (Abstract_i32.to_binary fun_i)
      in
      let min, max =
        Abstract_domain.Query.Binary_Lattice.to_unsigned_interval
          ~size:Value.Size.b32 query
      in
      if Z.geq max size || Z.lt min Z.zero then
        Log.err (fun m ->
          m "Call indirect with a possibily out of bounds index of the table" );

      (* TODO: alarm *)
      let all_call_results =
        Abstract_domain.Query.Binary_Lattice.fold_crop_unsigned
          ~size:Value.Size.b32 query ~inf:Z.zero ~sup:size []
          begin fun fun_i acc ->
          let fun_ref = Table.get t (Z.to_int fun_i) in
          match Ref.get_func fun_ref with
          | Null ->
            Log.err (fun m -> m "Call indirect on null");
            None :: acc
          | Type_mismatch ->
            Log.err (fun m -> m "Type mismatch on call indirect");
            None :: acc
          | Ref_value fun_ref ->
            let enum_query =
              Abstract_domain.Query.enum state.abs_state.ctx fun_ref
            in
            let fun_id =
              match
                Abstract_domain.Query.Enum_Lattice.is_singleton enum_query
              with
              | Some id -> id
              | None -> (* TODO *) assert false
            in
            let func = Env.get_func ~env fun_id in
            let func_type = get_func_type func in
            let type_matches =
              match (call_type_idx, func_type) with
              | Some expected, (Some got, _) ->
                let types = Env.get_types ~env:state.env in
                let type_groups = Env.get_type_groups ~env:state.env in
                Binary.is_subtype types type_groups types type_groups ~got
                  ~expected
              | Some _expected, (None, ft) -> Binary.func_type_eq ft typ_i
              | _, _ -> Binary.func_type_eq (snd func_type) typ_i
            in
            if not type_matches then None :: acc
            else eval_vfunc state func fun_id instr :: acc
        end
      in
      List.fold_left join_opt None all_call_results
    | ht ->
      (* TODO: warn, type mismatch *)
      Log.err (fun m -> m "Call indirect on %a" Binary.pp_heap_type ht);
      None

  and eval_instr ({ abs_state; env } as state : State.t) :
    Binary.instr Annotated.t -> State.t option * JumpMap.t =
   fun instr ->
    let { ctx; stack; locals; _ } : Abstract_state.t = abs_state in
    Log.debug (fun m -> m "abstract state : %a" State.pp state);
    Log.info (fun m -> m "stack         : [ %a ]" (Stack.pp ctx) stack);
    (* Log.info (fun m -> *)
    (*   m "ctx           : [ %a ]" Abstract_domain.context_pretty ctx ); *)
    Log.info (fun m ->
      m "locals        : [ %a ]"
        (Abstract_locals.pp (Value.pp_with_ctx ctx))
        locals );
    Log.info (fun m ->
      m "running instr : %a" (Binary.pp_instr ~short:true) instr.raw );
    match instr.raw with
    | Call call_idx ->
      let func = Env.get_func ~env call_idx in
      let new_state = eval_vfunc state func call_idx instr in
      (new_state, JumpMap.empty)
    | Block (_str_opt, bt, expr) ->
      Trace.trace_wasm_step Block_start (Some state) instr;
      let next_state, jt = eval_expr state expr in
      let param_size, res_size =
        match bt with
        | Some (_i, (_params, res)) -> (List.length _params, List.length res)
        | None -> (0, 0)
      in
      let body_state =
        let stack = Abstract_stack.keep state.abs_state.stack param_size in
        let abs_state = { state.abs_state with stack } in
        { state with abs_state }
      in
      let next_state, jt = eval_expr body_state expr in
      let jumps_br0 = join_jts res_size (JumpMap.find_opt (I 0) jt) in
      let joined_state = join_opt next_state jumps_br0 in
      let joined_state =
        Option.map
          (fun (joined_state : State.t) ->
            let stack = Stack.drop_n state.abs_state.stack param_size in
            let stack = joined_state.abs_state.stack @ stack in
            let abs_state = { joined_state.abs_state with stack } in
            { joined_state with abs_state } )
          joined_state
      in
      begin match (next_state, jumps_br0) with
      | Some _, Some _ ->
        Trace.trace_wasm_step Join joined_state instr
          ~inputs:[ ("fallthrough", next_state); ("br 0", jumps_br0) ]
      | _, _ -> ()
      end;
      let jt =
        (* TODO on peut avoir une paire de (int * map) pour ne pas avoir à decr la liste immédiatement *)
        JumpMap.decr jt
      in
      Trace.trace_wasm_step Block_end joined_state instr;
      (joined_state, jt)
    | If_else (_, bt, expr_then, expr_else) ->
      Trace.trace_wasm_step Block_start (Some state) instr;
      let b, stack = Stack.pop_bool stack ctx in
      let joined_state, jt =
        begin match
          ( Abstract_domain.assume ctx b
          , Abstract_domain.assume ctx (Abstract_boolean.not ctx b) )
        with
        | Some ctx, None ->
          eval_instr
            { state with abs_state = { abs_state with stack; ctx } }
            (Annotated.dummy (Binary.Block (None, bt, expr_then)))
        | None, Some ctx ->
          eval_instr
            { state with abs_state = { abs_state with stack; ctx } }
            (Annotated.dummy (Binary.Block (None, bt, expr_else)))
        | None, None -> assert false
        | Some ctx_true, Some ctx_false ->
          let strue = { abs_state with stack; ctx = ctx_true } in
          let sfalse = { abs_state with stack; ctx = ctx_false } in
          let then_state, then_jt =
            eval_instr
              { state with abs_state = strue }
              (Annotated.dummy (Binary.Block (None, bt, expr_then)))
          in
          let else_state, else_jt =
            eval_instr
              { state with abs_state = sfalse }
              (Annotated.dummy (Binary.Block (None, bt, expr_else)))
          in
          let joined_state, jt =
            join_X (then_state, then_jt) (else_state, else_jt)
          in
          Trace.trace_wasm_step Join joined_state instr
            ~inputs:[ ("then", then_state); ("else", else_state) ];
          (joined_state, jt)
        end
      in
      Trace.trace_wasm_step Block_end joined_state instr;
      (joined_state, jt)
    | Loop (_str_opt, bt, body) ->
      Trace.trace_wasm_step Block_start (Some state) instr;
      let widening_id = Domains.Sig.Widening_Id.fresh () in
      let nb_params =
        match bt with
        | Some (_i, (params, _res)) -> List.length params
        | None -> 0
      in
      let outer_stack = Stack.drop_n stack nb_params in
      let head0 =
        let stack = Stack.keep stack nb_params in
        { state with abs_state = { state.abs_state with stack } }
      in
      (* returns 
       - state at the end of the iteration
       - jump targets
       - state at the end of the iteration joined with jump targets at zero 
          (This is always None for the case of a loop with no feedback state) *)
      let fixpoint_step head =
        let next_state, jt = eval_expr head body in
        let feedback_state = join_jts nb_params (JumpMap.find_opt (I 0) jt) in
        (next_state, jt, Option.map (join head0) feedback_state)
      in
      let rec fixpoint head =
        let ((_, _, new_head) as res) = fixpoint_step head in
        match new_head with
        | None -> (head, res)
        | Some new_head ->
          let widened, included = widen widening_id head new_head in
          Trace.record_wasm_step Widen None instr
            ~inputs:
              [ ("init", Some head0)
              ; ("previous", Some head)
              ; ("next", Some new_head)
              ]
            ~converged:(Some included);
          if included then (head, res) else fixpoint widened
      in
      let narrow (head, ((_, _, new_head) as res)) =
        match new_head with
        | Some new_head -> (new_head, fixpoint_step new_head)
        | _ -> (head, res)
      in
      let widened = fixpoint head0 in
      let _head, (final_state, final_jts, _) = narrow widened in
      let exit_state =
        Option.map
          (fun (s : State.t) ->
            let stack = s.abs_state.stack @ outer_stack in
            { s with abs_state = { s.abs_state with stack } } )
          final_state
      in
      let jts = JumpMap.decr final_jts in
      Trace.record_wasm_step Block_end exit_state instr;
      (exit_state, jts)
    | Br i ->
      let res = None in
      let jts = JumpMap.of_list [ (I i, [ state ]) ] in
      Trace.trace_wasm_step Step res instr;
      (res, jts)
    | Br_if i ->
      let b, stack = Stack.pop_bool stack ctx in
      let jt_if =
        match Abstract_domain.assume ctx b with
        | Some ctx ->
          let abs_state = { abs_state with stack; ctx } in
          let state = { state with abs_state } in
          JumpMap.of_list [ (I i, [ state ]) ]
        | None -> JumpMap.empty
      in
      let state =
        match Abstract_domain.assume ctx (Abstract_boolean.not ctx b) with
        | Some ctx ->
          let abs_state = { abs_state with stack; ctx } in
          Some { state with abs_state }
        | None -> None
      in
      Trace.trace_wasm_step Step state instr;
      (state, jt_if)
    | Br_table (cases, default) ->
      let v, stack = Stack.pop_i32 stack in
      let nb_cases = Array.length cases |> Int32.of_int in
      let default =
        match
          Abstract_domain.assume ctx
            (Abstract_i32.ge_u ctx v (Abstract_i32.of_int32 ctx nb_cases))
        with
        | Some ctx ->
          let abs_state = { abs_state with ctx; stack } in
          let state = { state with abs_state } in
          JumpMap.of_list [ (JumpMap.Key.I default, [ state ]) ]
        | None -> JumpMap.empty
      in
      let cases =
        Array.mapi
          (fun i jump_i ->
            ( jump_i
            , Abstract_domain.assume ctx
                (Abstract_i32.eq ctx v
                   (Abstract_i32.of_int32 ctx (Int32.of_int i)) ) ) )
          cases
      in
      let all_cases =
        Array.fold_left
          (fun acc (i, c) ->
            match c with
            | Some ctx ->
              let abs_state = { abs_state with ctx; stack } in
              let state = { state with abs_state } in
              JumpMap.append acc
              @@ JumpMap.singleton (JumpMap.Key.I i) [ state ]
            | None -> acc )
          default cases
      in
      Trace.trace_wasm_step Step None instr;
      (None, JumpMap.of_list all_cases)
    | Return ->
      Trace.trace_wasm_step Step None instr;
      (None, JumpMap.of_list [ (Ret, [ state ]) ])
    | Simple i ->
      let uuid = instr.uuid in
      let state = S.eval_instr gen_new_value state ~uuid i in
      let state =
        match state with State state -> Some state | Unreachable -> None
      in
      Trace.trace_wasm_step Step state instr;
      (state, JumpMap.empty)
    | Call_ref type_i ->
      let state = call_ref state type_i instr in
      (state, JumpMap.empty)
    | Call_indirect (tbl_i, typ_i) ->
      let state = call_indirect ~env state instr (tbl_i, typ_i) in
      (state, JumpMap.empty)
    | Br_on_non_null _
    | Br_on_cast (_, _, _)
    | Br_on_cast_fail (_, _, _)
    | Return_call _
    | Return_call_indirect (_, _)
    | Return_call_ref _ | Br_on_null _ ->
      (* TODO! *) assert false
end

module ConcreteFixpoint = DenotFixpoint (Abstract_interpreter_simple)

let eval_exprs ~env ~(modul : Env.modul) abs_state =
  (* TODO: init_code is no more an exprs, it's a regular expr now, this function can probably be removed and eval_expr could be used instead! *)
  let init_code = Env.get_initialization_code ~env ~modul in
  let state = { State.abs_state; env } in
  match ConcreteFixpoint.eval_expr state (Annotated.dummy init_code) with
  | None, _mapping -> state
  | Some state, _mapping -> state

let modul ~env ~(modul : Env.modul) =
  let abs_state = Abstract_state.empty () in
  let abs_state = { abs_state with ctx = Env.get_context ~env } in
  eval_exprs ~env ~modul abs_state

let exec_vfunc_from_outside ~env ~ctx ~stack
  (func : Abstract_extern.Func.t Kind.func) =
  let abs_state = Abstract_state.empty_exec_state ~ctx ~stack in
  try
    match func with
    | Kind.Wasm func -> (
      let locals =
        Abstract_locals.of_list (List.mapi (fun i v -> (i, v)) stack)
      in
      let abs_state = { abs_state with stack; locals } in
      let state : State.t = { abs_state; env } in
      let fake_instr = Annotated.dummy (Binary.Call 0) in
      match ConcreteFixpoint.eval_func state 0 func fake_instr with
      | Some state -> Ok state
      | None -> Fmt.error_msg "failed" )
    | Extern f -> (
      let stack = exec_extern_func abs_state f in
      match Abstract_monad.run stack abs_state with
      | None -> Fmt.error_msg "failed"
      | Some (stack, abs_state) ->
        let abs_state = { abs_state with stack } in
        Ok { abs_state; env } )
  with Stack_overflow -> Error `Call_stack_exhausted
