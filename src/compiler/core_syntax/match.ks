use (import "./_common.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let { value, cases_ast } = root
        |> AstHelpers.expect_two_children(:Some { "value", "cases" });
    let value = compile[PlaceExpr](value, .expected_ty = :None);
    let mut cases = ArrayList.new[MatchCase]();
    let mut ty = expected_ty;
    for case_ast in cases_ast |> ast_iter_union do (
        let group = case_ast |> AstHelpers.expect_rule("core:fn");
        let pattern = &group^.children
            |> Tuple.get_named(&RcStr.allocate("args"))
            |> Ast.unwrap_child_value;
        let body = &group^.children
            |> Tuple.get_named(&RcStr.allocate("body"))
            |> Ast.unwrap_child_value;
        let pattern = compile[Pattern](pattern, .expected_ty = :Some value^.ty);
        with Scope.Context = Scope.new(
            .parent = :Some (@current Scope.Context),
            .recursive = false,
        );
        Scope.inject_pattern_bindings(&pattern);
        let body = compile[Expr](body, .expected_ty = ty);
        ty = :Some body^.ty;
        &mut cases |> ArrayList.push_back({ .pattern, .body });
    );
    let ty = ty
        |> Option.or_else(() => expected_ty)
        |> Option.unwrap_or_else(Ty.new_not_inferred);
    {
        .shape = :Expr :Match {
            .value,
            .cases,
        },
        .ty = check_expected(
            ty,
            .expected_ty,
            .span = ast^.span,
        ),
    }
);

include_ast impl_any_expr_syntax(
    "match",
    compile_impl,
)
