use (import "./_common.ks").*;

const parse_fn_signature = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_fn_ty :: Option.t[type (&FnTy)],
) -> {
    .fn_ty :: FnTy,
    .arg_patterns :: ArrayList.t[Pattern],
} => (
    let args_ast = &root^.children
        |> Tuple.get_named(&RcStr.allocate("args"))
        |> Ast.unwrap_child_value;
    let args_ast = args_ast
        |> AstHelpers.unwrap_optional("core:scope");
    let mut arg_patterns = ArrayList.new();
    let mut args_asts = args_ast
        |> iter_comma_separated_list
        |> ArrayList.from_iter;
    if expected_fn_ty is :Some expected_fn_ty then (
        let expected_args_len = &expected_fn_ty^^.args |> ArrayList.length;
        let actual_args_len = &args_asts |> ArrayList.length;
        if expected_args_len != actual_args_len then (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = args_ast^.span,
                .message = () => (
                    locked_output.write_str("Expected a function taking ");
                    locked_output.write_str(&to_string(expected_args_len) |> as_str);
                    locked_output.write_str(" arguments, got ");
                    locked_output.write_str(&to_string(actual_args_len) |> as_str);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
    );
    for { i, arg } in args_asts |> ArrayList.into_iter |> std.iter.enumerate do (
        let expected_arg_ty = expected_fn_ty
            |> Option.map(expected_fn_ty => expected_fn_ty^^.args.[i]);
        &mut arg_patterns |> ArrayList.push_back(compile[Pattern](arg, .expected_ty = expected_arg_ty));
    );
    let expected_result_ty = expected_fn_ty
        |> Option.map(expected_fn_ty => expected_fn_ty^^.result);
    let result_type = &root^.children
        |> Tuple.get_named_opt(&RcStr.allocate("result"))
        |> Option.map(result_group => (
            let result_group = result_group
                |> Ast.unwrap_child_group;
            let result_type_ast = &result_group^.children
                |> Tuple.get_unnamed(0)
                |> Ast.unwrap_child_value;
            let result_type = eval_ast_as_ty(result_type_ast);
            if expected_result_ty is :Some expected_result_ty then (
                type_check(
                    .actual = result_type,
                    .expected = expected_result_ty,
                    .span = result_type_ast^.span,
                );
            );
            result_type
        ))
        |> Option.or_else(() => expected_result_ty)
        |> Option.unwrap_or_else(() => (
            Ty.new_not_inferred()
        ));
    let fn_ty = Rc.new({
        .args = &arg_patterns
            |> ArrayList.iter
            |> std.iter.map(pattern => pattern^^.ty)
            |> ArrayList.from_iter,
        .result = result_type,
    });
    { .fn_ty, .arg_patterns }
);

const compile_fn = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let mut do_type_check = false;
    let expected_fn_ty :: Option.t[type (&FnTy)] = expected_ty
        |> Option.and_then(expected_ty => with_return (
            let inferred = &expected_ty |> Ty.ensure_inferred_or(() => (
                do_type_check = true;
                return :None
            ));
            match inferred^ with (
                | :Fn ref ty => :Some ty
                | _ => (
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Compiler,
                        .span = ast^.span,
                        .message = () => (
                            locked_output.write_str("Expected ");
                            Ty.print(&expected_ty);
                            locked_output.write_str(", found function");
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                )
            )
        ));
    let { .fn_ty, .arg_patterns } = parse_fn_signature(ast, .root, .expected_fn_ty);
    let body_ast = &root^.children
        |> Tuple.get_named(&RcStr.allocate("body"))
        |> Ast.unwrap_child_value;
    let body = (
        with Scope.Context = Scope.new(
            .parent = :Some (@current Scope.Context),
            .recursive = false,
        );
        for arg_pattern in &arg_patterns |> ArrayList.iter do (
            Scope.inject_pattern_bindings(arg_pattern);
        );
        let body_ast = body_ast^;
        Lazy.new(@move () => (
            compile[Expr](&body_ast, .expected_ty = :Some fn_ty^.result)
        ))
    );
    let ty = Ty.new_inferred(:Fn fn_ty);
    if do_type_check then (
        if expected_ty is :Some expected_ty then (
            type_check(
                .actual = ty,
                .expected = expected_ty,
                .span = ast^.span,
            );
        );
    );
    {
        .shape = :Expr :Fn { .args = arg_patterns, .body },
        .ty,
    }
);

{
    .parse_fn_signature,
    .compile_fn = include_ast impl_any_expr_syntax(
        "fn",
        compile_fn,
    ),
}
