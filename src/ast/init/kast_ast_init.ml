open Std
open Kast_util
open Kast_types

module InitAst = struct
  type ctx = (int, Ast.t) Hashtbl.t
  type _ Effect.t += GetCtx : ctx Effect.t

  let rec init_ast : Kast_ast.T.t -> Ast.t =
    fun ast ->
    let id = Obj.magic ast in
    let ctx = Effect.perform GetCtx in
    match Hashtbl.find_opt ctx id with
    | Some result -> result
    | None ->
      let shape : Ast.shape =
        match ast.shape with
        | Empty -> Empty
        | Simple simple -> Simple simple
        | String { delimeter; parts; open_span; close_span } ->
          String
            { delimeter
            ; parts = parts |> List.map init_string_part
            ; open_span
            ; close_span
            }
        | Complex { rule; root } -> Complex { rule; root = init_ast_group root }
        | Syntax { comments_before; mode; tokens; value_after } ->
          Syntax
            { comments_before
            ; mode
            ; tokens
            ; value_after = value_after |> Option.map init_ast
            }
        | Error { parts } -> Error { parts = parts |> List.map init_ast_part }
      in
      let data : Ast.Data.t =
        { span = ast.data
        ; hygiene = DefSite
        ; def_site = { compiler = None; interpreter = None }
        }
      in
      let result : Ast.t = { shape; data } in
      Hashtbl.replace ctx id result;
      result

  and init_string_part : Kast_ast.T.str_part -> Ast.str_part = function
    | Content { raw; contents; span } -> Content { raw; contents; span }
    | Interpolate { escaper_span; fmt; value } ->
      Interpolate
        { escaper_span
        ; fmt = fmt |> Option.map init_interpolated_inner
        ; value = value |> init_interpolated_inner
        }

  and init_interpolated_inner : Kast_ast.T.interpolated_inner -> Ast.interpolated_inner =
    fun { open_span; ast; close_span } -> { open_span; ast = init_ast ast; close_span }

  and init_ast_child : Kast_ast.T.child -> Ast.child =
    fun child ->
    match child with
    | Ast ast -> Ast (init_ast ast)
    | Group g -> Group (init_ast_group g)

  and init_ast_group : Kast_ast.T.group -> Ast.group =
    fun { rule; parts; children; span } ->
    let children = children |> Tuple.map init_ast_child in
    { rule; parts = parts |> List.map init_ast_part; children; span }

  and init_ast_part : Kast_ast.T.part -> Ast.part =
    fun part ->
    match part with
    | Comment c -> Comment c
    | Value ast -> Value (init_ast ast)
    | Keyword k -> Keyword k
    | Group g -> Group (init_ast_group g)
  ;;

  let init_ast ast =
    let ctx : ctx = Hashtbl.create 0 in
    try init_ast ast with
    | effect GetCtx, k -> Effect.continue k ctx
  ;;
end

let init_ast = InitAst.init_ast

module InitAstDefSite = struct
  type ctx =
    { inited : (int, Ast.t) Hashtbl.t
    ; def_site : Types.def_site
    }

  type _ Effect.t += GetCtx : ctx Effect.t

  let rec init_ast : Ast.t -> Ast.t =
    fun ast ->
    let id = Obj.magic ast in
    let ctx = Effect.perform GetCtx in
    match Hashtbl.find_opt ctx.inited id with
    | Some result -> result
    | None ->
      let shape : Ast.shape =
        match ast.shape with
        | Empty -> Empty
        | Simple simple -> Simple simple
        | String { delimeter; parts; open_span; close_span } ->
          String
            { delimeter
            ; parts = parts |> List.map init_string_part
            ; open_span
            ; close_span
            }
        | Complex { rule; root } -> Complex { rule; root = init_ast_group root }
        | Syntax { comments_before; mode; tokens; value_after } ->
          Syntax
            { comments_before
            ; mode
            ; tokens
            ; value_after = value_after |> Option.map init_ast
            }
        | Error { parts } -> Error { parts = parts |> List.map init_ast_part }
      in
      let data : Ast.Data.t =
        { span = ast.data.span
        ; hygiene = ast.data.hygiene
        ; def_site =
            { compiler = ast.data.def_site.compiler |> Option.or_ ctx.def_site.compiler
            ; interpreter =
                ast.data.def_site.interpreter |> Option.or_ ctx.def_site.interpreter
            }
        }
      in
      let result : Ast.t = { shape; data } in
      Hashtbl.replace ctx.inited id result;
      result

  and init_string_part : Ast.str_part -> Ast.str_part = function
    | Content { raw; contents; span } -> Content { raw; contents; span }
    | Interpolate { escaper_span; fmt; value } ->
      Interpolate
        { escaper_span
        ; fmt = fmt |> Option.map init_interpolated_inner
        ; value = value |> init_interpolated_inner
        }

  and init_interpolated_inner : Ast.interpolated_inner -> Ast.interpolated_inner =
    fun { open_span; ast; close_span } -> { open_span; ast = init_ast ast; close_span }

  and init_ast_child : Ast.child -> Ast.child =
    fun child ->
    match child with
    | Ast ast -> Ast (init_ast ast)
    | Group g -> Group (init_ast_group g)

  and init_ast_group : Ast.group -> Ast.group =
    fun { rule; parts; children; span } ->
    let children = children |> Tuple.map init_ast_child in
    { rule; parts = parts |> List.map init_ast_part; children; span }

  and init_ast_part : Ast.part -> Ast.part =
    fun part ->
    match part with
    | Comment c -> Comment c
    | Value ast -> Value (init_ast ast)
    | Keyword k -> Keyword k
    | Group g -> Group (init_ast_group g)
  ;;

  let init_ast def_site ast =
    let ctx : ctx = { inited = Hashtbl.create 0; def_site } in
    try init_ast ast with
    | effect GetCtx, k -> Effect.continue k ctx
  ;;
end

let init_ast_def_site = InitAstDefSite.init_ast
