open Std
open Kast_util
open Compiler_types
open Kast_types
open Error
module Inference = Kast_inference

let get_data = get_data

module CompiledKind = struct
  type 'a t = 'a compiled_kind

  let print : 'a. formatter -> 'a compiled_kind -> unit =
    fun (type a) fmt (kind : a compiled_kind) : unit ->
    match kind with
    | Assignee -> fprintf fmt "assignee expr"
    | Expr -> fprintf fmt "expr"
    | TyExpr -> fprintf fmt "type expr"
    | Pattern -> fprintf fmt "pattern"
    | PlaceExpr -> fprintf fmt "place expr"
  ;;
end

module type S = sig
  val state : State.t
  val compile : 'a. ?state:State.t -> 'a compiled_kind -> Ast.t -> 'a
end

let update_module (module C : S) state : (module S) =
  (module struct
    let state = state

    let compile ?state:state_override kind ast =
      let state = state_override |> Option.value ~default:state in
      C.compile ~state kind ast
    ;;
  end)
;;

type compiler = { compile : 'a. 'a compiled_kind -> Ast.t -> 'a }

let update_data : 'a. 'a compiled_kind -> 'a -> (ir_data -> ir_data) -> 'a =
  fun (type a) (kind : a compiled_kind) (compiled : a) (f : ir_data -> ir_data) : a ->
  match kind with
  | Expr -> { compiled with data = f compiled.data }
  | Assignee -> { compiled with data = f compiled.data }
  | TyExpr -> { compiled with data = f compiled.data }
  | Pattern -> { compiled with data = f compiled.data }
  | PlaceExpr -> { compiled with data = f compiled.data }
;;

type 'a evaled_kind =
  | Expr : (expr * value) evaled_kind
  | TyExpr : (Expr.ty * ty) evaled_kind
  | Pattern : pattern evaled_kind

let data_append
      (type a)
      (added_kind : a evaled_kind)
      (added : a)
      (type b)
      (kind : b compiled_kind)
      (compiled : b)
  : unit
  =
  let evaled = (get_data kind compiled).evaled in
  match added_kind with
  | TyExpr -> evaled.ty_exprs <- added :: evaled.ty_exprs
  | Expr -> evaled.exprs <- added :: evaled.exprs
  | Pattern -> evaled.patterns <- added :: evaled.patterns
;;

let data_add
      (type a)
      (added_kind : a evaled_kind)
      (added : a)
      (type b)
      (kind : b compiled_kind)
      (compiled : b)
  : b
  =
  data_append added_kind added kind compiled;
  compiled
;;

let set_evaled (value : value) (type b) (kind : b compiled_kind) (compiled : b) : b =
  (get_data kind compiled).evaled.value <- Some value;
  compiled
;;

let eval_ty (module C : S) (ast : Ast.t) : ty * Expr.ty =
  let ty_expr = C.compile TyExpr ast in
  let ty : ty =
    ty_expr.data.signature.ty
    |> Inference.Ty.expect_inferred_as
         ~span:ty_expr.data.span
         (Ty.inferred ~span:ty_expr.data.span T_Ty);
    Kast_interpreter.eval_ty C.state.interpreter ty_expr
  in
  ty, ty_expr
;;

let eval ~(ty : ty) (module C : S) (ast : Ast.t) : value * expr =
  let expr = C.compile Expr ast in
  let value : value =
    expr.data.signature.ty |> Inference.Ty.expect_inferred_as ~span:expr.data.span ty;
    Kast_interpreter.eval C.state.interpreter expr
  in
  value, expr
;;

let temp_expr (module C : S) (ast : Ast.t) : Expr.Place.t =
  let expr = C.compile Expr ast in
  PE_Temp expr |> Init.init_place_expr ast.data.span C.state
;;

let rec handle_parser_imports : 'a. (unit -> 'a) -> (module S) -> 'a =
  fun f (module C : S) ->
  try f () with
  | effect Kast_parser.Import (span, uri), k ->
    let imported =
      calculate_import ~prelude:(not C.state.no_std) ~span (module C : S) uri
    in
    Log.trace (fun log ->
      log "Imported ruleset: %a" Kast_parser.Ruleset.print imported.parser_ruleset);
    Std.Effect.continue k imported.parser_ruleset

and prelude_expr (module C : S) : expr =
  let prelude = [%include_file "prelude.ks"] in
  let prelude_parsed =
    try
      Kast_parser.parse
        { contents = prelude; uri = Uri.fake "prelude" }
        Kast_default_syntax.ruleset
    with
    | effect Kast_parser.Import _, k -> Std.Effect.continue k Kast_parser.Ruleset.empty
  in
  C.compile Expr (prelude_parsed.ast |> Kast_ast_init.init_ast)

and calculate_import ?(prelude : bool = true) ~(span : span) (module C : S) (uri : Uri.t)
  : State.imported
  =
  let cache = C.state.cache in
  match UriMap.find_opt uri cache.imported with
  | None ->
    Log.trace (fun log -> log "Importing %a" Uri.print uri);
    Effect.perform (CompilerEffect.FileStartedProcessing uri);
    cache.imported <- UriMap.add uri (InProgress : State.import) cache.imported;
    let imported =
      Fun.protect
        ~finally:(fun () -> cache.imported <- UriMap.remove uri cache.imported)
        (fun () ->
           let state = !State.default ~no_std:C.state.no_std (Uri uri) ~cache in
           let (module C : S) = update_module (module C) state in
           state.currently_compiled_file <- Some uri;
           if prelude
           then (
             let _ : value =
               Kast_interpreter.eval C.state.interpreter (prelude_expr (module C))
             in
             ());
           let source = Source.read uri in
           let parsed =
             (module C)
             |> handle_parser_imports (fun () ->
               Kast_parser.parse source Kast_default_syntax.ruleset)
           in
           let expr = C.compile Expr (parsed.ast |> Kast_ast_init.init_ast) in
           let value : value = Kast_interpreter.eval state.interpreter expr in
           Effect.perform
             (CompilerEffect.FileImported { uri; parsed; compiled = expr; value });
           let imported : State.imported =
             { value
             ; parser_ruleset = parsed.ruleset_with_all_new_syntax
             ; custom_syntax_impls = state.custom_syntax_impls
             ; cast_impls = state.interpreter.cast_impls
             ; set_natives = state.interpreter.natives
             }
           in
           let { value; custom_syntax_impls; cast_impls; parser_ruleset = _; set_natives }
             : State.imported
             =
             imported
           in
           Kast_inference_completion.complete_value value;
           custom_syntax_impls
           |> Hashtbl.iter (fun _id impl -> Kast_inference_completion.complete_value impl);
           let { map = cast_impls; as_module = cast_as_module } : Types.cast_impls =
             cast_impls
           in
           cast_impls
           |> Types.ValueMap.iter (fun target impls ->
             Kast_inference_completion.complete_value target;
             impls
             |> Types.ValueMap.iter (fun value impl ->
               Kast_inference_completion.complete_value value;
               Kast_inference_completion.complete_value impl));
           cast_as_module
           |> Types.ValueMap.iter (fun value impl ->
             Kast_inference_completion.complete_value value;
             Kast_inference_completion.complete_value impl);
           imported)
    in
    cache.imported <- UriMap.add uri (Imported imported : State.import) cache.imported;
    Log.trace (fun log -> log "Imported %a" Uri.print uri);
    imported
  | Some (Imported value) ->
    Log.trace (fun log -> log "Imported from cache %a" Uri.print uri);
    value
  | Some InProgress ->
    State.Cache.log_state cache;
    error span "No recursive imports!";
    { value = V_Error |> Value.inferred ~span
    ; parser_ruleset = Kast_parser.Ruleset.empty
    ; custom_syntax_impls = Hashtbl.create 0
    ; cast_impls = { map = Types.ValueMap.empty (); as_module = Types.ValueMap.empty () }
    ; set_natives = { by_name = StringMap.empty }
    }
;;

let rec import ?(prelude : bool = true) ~(span : span) (module C : S) (uri : Uri.t)
  : State.imported
  =
  let prelude = prelude && not C.state.no_std in
  C.state.cache |> State.Cache.add_dependency ~dependent:span.uri ~dependency:uri;
  let result : State.imported = calculate_import ~prelude ~span (module C) uri in
  Log.trace (fun log ->
    log "imported (maybe cached) %a at %a" Uri.print uri Span.print span);
  Log.trace (fun log ->
    log
      "importing %d custom syntax impls (existing=%d) from %a into %a: %a"
      (Hashtbl.length result.custom_syntax_impls)
      (Hashtbl.length C.state.custom_syntax_impls)
      Uri.print
      uri
      (Option.print Uri.print)
      C.state.currently_compiled_file
      (List.print Id.print)
      (Hashtbl.to_seq result.custom_syntax_impls
       |> List.of_seq
       |> List.map (fun (id, _) -> id)));
  Hashtbl.replace_seq
    C.state.custom_syntax_impls
    (Hashtbl.to_seq result.custom_syntax_impls);
  (* TODO what if its going to be evaluated in a different interpreter? *)
  C.state.interpreter.natives.by_name
  <- StringMap.union
       (fun _ a _ -> Some a)
       C.state.interpreter.natives.by_name
       result.set_natives.by_name;
  result.cast_impls.map
  |> Types.ValueMap.iter (fun target impls ->
    impls
    |> Types.ValueMap.iter (fun value impl ->
      Log.trace (fun log ->
        log
          "Imported impl %a as %a = %a"
          Value.print
          value
          Value.print
          target
          Value.print
          impl)));
  result.cast_impls.as_module
  |> Types.ValueMap.iter (fun value impl ->
    Log.trace (fun log ->
      log "Imported impl %a as module = %a" Value.print value Value.print impl);
    Log.trace (fun log -> log "Imported impl %a as module" Value.print value));
  C.state.interpreter.cast_impls.map
  <- Types.ValueMap.union
       (fun target impls_a impls_b ->
          Some
            (Types.ValueMap.union
               (fun value a b ->
                  if not (Repr.phys_equal a b)
                  then
                    error
                      span
                      "conflicting impls of cast %a as %a (%a and %a)"
                      Value.print
                      value
                      Value.print
                      target
                      Value.print
                      a
                      Value.print
                      b;
                  Some a)
               impls_a
               impls_b))
       C.state.interpreter.cast_impls.map
       result.cast_impls.map;
  C.state.interpreter.cast_impls.as_module
  <- Types.ValueMap.union
       (fun value a b ->
          if not (Repr.phys_equal a b)
          then error span "conflicting impls of cast %a as module" Value.print value;
          Some a)
       C.state.interpreter.cast_impls.as_module
       result.cast_impls.as_module;
  result
;;

let add_local ~(only_compiler : bool) (local : State.Scope.local) (state : State.t) : unit
  =
  state.scopes <- state.scopes |> State.Scopes.add local;
  if not only_compiler
  then
    state.interpreter.scope
    |> Kast_interpreter.Scope.inject_binding (State.Scope.Local.binding local)
;;

let rec inject_pattern_bindings
          ~(only_compiler : bool)
          (pattern : pattern)
          (state : State.t)
  : unit
  =
  match pattern.shape with
  | P_Placeholder -> ()
  | P_Unit -> ()
  | P_Ref { mut = _; referenced } ->
    state |> inject_pattern_bindings ~only_compiler referenced
  | P_Binding { bind_mode = _; binding } ->
    state |> add_local ~only_compiler (Binding binding)
  | P_Tuple { guaranteed_anonymous = _; parts } ->
    parts
    |> List.iter (fun (part : _ Types.tuple_part_of) ->
      match part with
      | Field { label = _; label_span = _; field = field_pattern } ->
        state |> inject_pattern_bindings ~only_compiler field_pattern
      | Unpack pattern_to_unpack ->
        state |> inject_pattern_bindings ~only_compiler pattern_to_unpack)
  | P_Variant { label = _; label_span = _; value } ->
    (match value with
     | None -> ()
     | Some value -> inject_pattern_bindings ~only_compiler value state)
  | P_Error -> ()
;;

let rec inject_assignee_bindings
          ~(only_compiler : bool)
          (assignee : Expr.assignee)
          (state : State.t)
  : unit
  =
  match assignee.shape with
  | A_Placeholder -> ()
  | A_Unit -> ()
  | A_Place _ -> ()
  | A_Tuple { guaranteed_anonymous = _; parts } ->
    parts
    |> List.iter (fun (part : _ Types.tuple_part_of) ->
      match part with
      | Field { label = _; label_span = _; field = assignee_field } ->
        state |> inject_assignee_bindings ~only_compiler assignee_field
      | Unpack assignee_to_unpack ->
        state |> inject_assignee_bindings ~only_compiler assignee_to_unpack)
  | A_Let pattern -> state |> inject_pattern_bindings ~only_compiler pattern
  | A_Error -> ()
;;

let finish_compiling (def : Types.maybe_compiled_fn) (compiled : Types.compiled_fn) =
  def.compiled <- Some compiled;
  let fs = def.on_compiled in
  def.on_compiled <- [];
  fs |> List.iter (fun f -> f ())
;;

type looked_up_local =
  | Const of
      { place : place
      ; binding : binding option
      }
  | Binding of binding

let is_ty_blocked (ty : ty) =
  match ty.var |> Inference.Var.inferred_opt with
  | None -> false
  | Some (T_Blocked _) -> true
  | Some _ -> false
;;

let is_blocked (value : value) =
  match value.var |> Inference.Var.inferred_opt with
  | None -> false
  | Some (V_Blocked _) -> true
  | Some (V_Ty ty) -> is_ty_blocked ty
  | Some _ -> false
;;

let local_lookup
      ~(state : State.t)
      def_site_interpreter_scope
      span
      (local : State.Scope.local)
  : looked_up_local
  =
  match local with
  | Const { place; binding } -> Const { place; binding = Some binding }
  | Binding binding ->
    (match def_site_interpreter_scope with
     | Some scope ->
       (match Kast_interpreter.Scope.find_opt binding.name scope with
        | Some place ->
          let value = Kast_interpreter.read_place place ~span ~state:state.interpreter in
          if is_blocked value
          then Binding binding
          else Const { place; binding = Some binding }
        | None -> Binding binding)
     | _ -> Binding binding)
;;

let rec local_place_expr def_site_interpreter_scope span state (local : State.Scope.local)
  =
  match local_lookup ~state def_site_interpreter_scope span local with
  | Const { place; _ } -> PE_Const place |> Init.init_place_expr span state
  | Binding binding -> PE_Binding binding |> Init.init_place_expr span state

and local_expr def_site_interpreter_scope span state (local : State.Scope.local) =
  E_Claim (local_place_expr def_site_interpreter_scope span state local)
  |> Init.init_expr span state
;;
