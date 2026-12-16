(* SPDX-License-Identifier: AGPL-3.0-or-later *)
(* Copyright © 2021-2026 OCamlPro *)
(* Written by the Owi programmers *)

open Syntax

(* The owi module of a concrete execution. Symbols take their values from
   [model]. When [replay] is true, a failed assertion means the bug was
   reproduced and is not an error. *)
let extern_module ~replay (model, malloc_zero_is_null) =
  let next =
    let next = ref ~-1 in
    fun () ->
      incr next;
      !next
  in
  let covered_labels = Hashtbl.create 16 in
  let scopes = ref Symbol_scope.empty in

  let add_sym i =
    (* the type doesn't matter, we just want the name for now *)
    let sym = Smtml.Symbol.(Fmt.str "symbol_%d" i @: Smtml.Ty.Ty_bitv 0) in
    scopes := Symbol_scope.symbol sym !scopes
  in

  let module M :
    Wasm_ffi_intf.S0
      with type 'a t := 'a Concrete_choice.t
       and type memory := Concrete_memory.t
       and type i32 := Concrete_value.i32
       and type i64 := Concrete_value.i64
       and type f32 := Concrete_value.f32
       and type f64 := Concrete_value.f64
       and type v128 := Concrete_value.v128 = struct
    let assume _ = Concrete_choice.return ()

    let assert' n =
      if not (Prelude.Int32.equal n 0l) then Concrete_choice.return ()
      else if replay then begin
        Log.info (fun m -> m "scopes : [%a]" Symbol_scope.pp !scopes);
        Log.app (fun m -> m "Assertion failure was correctly reached!");
        exit 0
      end
      else Concrete_choice.trap `Assert_failure

    let symbol_invisible_bool () = Concrete_choice.return 0l

    let symbol_i32 () =
      let i = next () in
      match model.(i) with
      | Concrete_value.I32 n ->
        add_sym i;
        Concrete_choice.return n
      | v ->
        Log.err (fun m ->
          m "Got value %a but expected a i32 value." Concrete_value.pp v );
        assert false

    let symbol_i64 () =
      let i = next () in
      match model.(i) with
      | Concrete_value.I64 n ->
        add_sym i;
        Concrete_choice.return n
      | v ->
        Log.err (fun m ->
          m "Got value %a but expected a i64 value." Concrete_value.pp v );
        assert false

    let symbol_f32 () =
      let i = next () in
      match model.(i) with
      | Concrete_value.F32 n ->
        add_sym i;
        Concrete_choice.return n
      | v ->
        Log.err (fun m ->
          m "Got value %a but expected a f32 value." Concrete_value.pp v );
        assert false

    let symbol_f64 () =
      let i = next () in
      match model.(i) with
      | Concrete_value.F64 n ->
        add_sym i;
        Concrete_choice.return n
      | v ->
        Log.err (fun m ->
          m "Got value %a but expected a f64 value." Concrete_value.pp v );
        assert false

    let symbol_v128 () =
      let i = next () in
      match model.(i) with
      | Concrete_value.V128 n ->
        add_sym i;
        Concrete_choice.return n
      | v ->
        Log.err (fun m ->
          m "Got value %a but expected a v128 value." Concrete_value.pp v );
        assert false

    let prune () =
      Log.err (fun m -> m "Unexpected prune call.");
      exit 121

    let exit (n : Concrete_value.i32) = exit (Int32.to_int n)

    let symbol_range _ _ =
      let i = next () in
      match model.(i) with
      | Concrete_value.I32 n ->
        add_sym i;
        Concrete_choice.return n
      | v ->
        Log.err (fun m ->
          m "Got value %a but expected a i32 value." Concrete_value.pp v );
        assert false

    let print_char c =
      Log.app (fun m -> m "%c" (char_of_int (Int32.to_int c)));
      Concrete_choice.return ()

    let in_replay_mode () = Concrete_choice.return (if replay then 1l else 0l)

    let malloc_zero_is_null () =
      match !Malloc_zero.mode with
      | Unique -> Concrete_choice.return 0l
      | Null -> Concrete_choice.return 1l
      | Both when not replay ->
        (* A run has no symbol to choose: --malloc-zero is unique or null. *)
        assert false
      | Both -> (
        match malloc_zero_is_null with
        | Some Smtml.Value.True -> Concrete_choice.return 1l
        | Some False -> Concrete_choice.return 0l
        | Some _ | None ->
          Log.err (fun m ->
            m
              "malloc_zero_is_null is not in the model: replay with the \
               --malloc-zero mode the model was produced with." );
          exit 121l )

    let rec make_str_null_terminated m accu i =
      let open Concrete_choice in
      let* p = Concrete_memory.load_8_u m i in
      let ch = char_of_int (Int32.to_int p) in
      if Char.equal ch '\x00' then return (List.rev accu |> Array.of_list)
      else
        make_str_null_terminated m (ch :: accu) (Int32.add i (Int32.of_int 1))

    let rec make_str_of_length m accu i len =
      let open Concrete_choice in
      if Int32.lt len i then return (List.rev accu |> Array.of_list)
      else
        let* c = Concrete_memory.load_8_u m i in
        let ch = char_of_int (Int32.to_int c) in
        make_str_of_length m (ch :: accu) (Int32.add i 1l) len

    let cov_label_is_covered id =
      let open Concrete_choice in
      let+ id = select_i32 id in
      if Hashtbl.mem covered_labels id then 1l else 0l

    let cov_label_set m id str_ptr =
      let open Concrete_choice in
      let+ chars = make_str_null_terminated m [] str_ptr in
      let str = String.init (Array.length chars) (Array.get chars) in
      Hashtbl.add covered_labels id str;
      Log.debug (fun m -> m "reached %ld@." id)

    let open_scope_null_terminated m strptr =
      let open Concrete_choice in
      let+ chars = make_str_null_terminated m [] strptr in
      let str = String.init (Array.length chars) (Array.get chars) in
      scopes := Symbol_scope.open_scope str !scopes

    let open_scope_of_length m strptr length =
      let open Concrete_choice in
      let+ chars = make_str_of_length m [] strptr length in
      let str = String.init (Array.length chars) (Array.get chars) in
      scopes := Symbol_scope.open_scope str !scopes

    let close_scope () =
      scopes := Symbol_scope.close_scope !scopes;
      Concrete_choice.return ()
  end
  in
  let open M in
  let open Concrete_extern.Func in
  let open Concrete_extern.Func.Syntax in
  [ ("i32_symbol", Extern_func (unit ^->. i32, symbol_i32))
  ; ("i64_symbol", Extern_func (unit ^->. i64, symbol_i64))
  ; ("f32_symbol", Extern_func (unit ^->. f32, symbol_f32))
  ; ("f64_symbol", Extern_func (unit ^->. f64, symbol_f64))
  ; ("v128_symbol", Extern_func (unit ^->. v128, symbol_v128))
  ; ("range_symbol", Extern_func (i32 ^-> i32 ^->. i32, symbol_range))
  ; ("assume", Extern_func (i32 ^->. unit, assume))
  ; ("assert", Extern_func (i32 ^->. unit, assert'))
  ; ("in_replay_mode", Extern_func (unit ^->. i32, in_replay_mode))
  ; ("malloc_zero_is_null", Extern_func (unit ^->. i32, malloc_zero_is_null))
  ; ("print_char", Extern_func (i32 ^->. unit, print_char))
  ; ("cov_label_is_covered", Extern_func (i32 ^->. i32, cov_label_is_covered))
  ; ( "cov_label_set"
    , Extern_func (memory 0 ^-> i32 ^-> i32 ^->. unit, cov_label_set) )
  ; ( "open_scope_null_terminated"
    , Extern_func (memory 0 ^-> i32 ^->. unit, open_scope_null_terminated) )
  ; ( "open_scope_of_length"
    , Extern_func (memory 0 ^-> i32 ^-> i32 ^->. unit, open_scope_of_length) )
  ; ("close_scope", Extern_func (unit ^->. unit, close_scope))
  ; ("prune", Extern_func (unit ^->. unit, prune))
  ; ("exit", Extern_func (i32 ^->. unit, exit))
  ]

let compile_file ~unsafe ~entry_point ~invoke_with_symbols filename model =
  let* env =
    Env.Concrete.link_extern_module
      ~env:(Env.Concrete.empty ~context:())
      ~name:"owi"
      (extern_module ~replay:true model)
  in

  let* m = Compile.Wasm.File.until_binary ~unsafe filename in
  let* m = Cmd_utils.set_entry_point entry_point invoke_with_symbols m in
  Compile.Wasm.Binary.until_concrete_link ~unsafe env ~name:None m

let parse_model replay_file =
  let* parse_fn =
    let ext = Fpath.get_ext replay_file in
    match String.lowercase_ascii ext with
    | ".json" -> Ok Symbol_scope.model_of_json
    | ".scfg" -> Ok Symbol_scope.model_of_scfg
    | _ -> Error (`Unsupported_file_extension ext)
  in
  let* file_content = Bos.OS.File.read replay_file in
  match parse_fn file_content with
  | Error (`Msg msg) -> Error (`Invalid_model msg)
  | Error _ as e -> e
  | Ok model ->
    (* Read by name, not with the other symbols *)
    let malloc_zero_is_null = Smtml.Model.evaluate model Malloc_zero.symbol in
    let bindings =
      Smtml.Model.get_bindings model
      |> List.filter (fun (sym, _v) ->
        not (Smtml.Symbol.equal sym Malloc_zero.symbol) )
    in
    (* TODO: is there a better/smarter way to get this value? *)
    let+ model =
      list_map
        (fun (_sym, v) ->
          match v with
          | Smtml.Value.False -> Ok (Concrete_value.I32 0l)
          | True -> Ok (Concrete_value.I32 1l)
          | Bitv bv when Smtml.Bitvector.numbits bv <= 32 ->
            Ok (Concrete_value.I32 (Smtml.Bitvector.to_int32 bv))
          | Bitv bv when Smtml.Bitvector.numbits bv <= 64 ->
            Ok (Concrete_value.I64 (Smtml.Bitvector.to_int64 bv))
          | Num (F32 n) -> Ok (Concrete_value.F32 (Float32.of_bits n))
          | Num (F64 n) -> Ok (Concrete_value.F64 (Float64.of_bits n))
          | Bitv bv ->
            Error
              (`Invalid_model
                 (Fmt.str "can not handle bitvectors of size %d"
                    (Smtml.Bitvector.numbits bv) ) )
          | Unit | Int _ | Real _ | Str _ | List _ | App _ | Nothing | Re_none
          | Re_all | Re_allchar | Array _ ->
            Error
              (`Invalid_model
                 (Fmt.str "unexpected value type: %a" Smtml.Value.pp v) ) )
        bindings
    in
    (Array.of_list model, malloc_zero_is_null)

let cmd ~unsafe ~replay_file ~source_file ~entry_point ~invoke_with_symbols =
  let* model = parse_model replay_file in
  let* modul, env =
    compile_file ~unsafe ~entry_point ~invoke_with_symbols source_file model
  in
  let module I = Interpret.Concrete (Interpret.Default_parameters) in
  let outcome, run_time =
    Benchmark.with_utime @@ fun () ->
    let to_run = I.modul ~env ~modul in
    let* _env =
      Concrete_choice.run_and_drop_state to_run Concrete_state.empty
    in
    Ok ()
  in
  Log.bench (fun m ->
    (* run_time shouldn't be none in bench mode *)
    let run_time = match run_time with None -> assert false | Some t -> t in
    m "Benchmarks:@[<v>interpreter time: %fms@]" (run_time *. 1000.) );
  let+ () = outcome in
  Log.app (fun m -> m "All OK!")
