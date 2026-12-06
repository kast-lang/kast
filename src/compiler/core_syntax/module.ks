use (import "./_common.ks").*;

const compile_module_body = (
    body :: &Ast.t,
    .expected_ty :: Option.t[Ty],
) -> Expr => (
    with Scope.Context = Scope.new(
        .parent = :Some (@current Scope.Context),
        .recursive = true,
    );
    let body = compile[Expr](body, .expected_ty = :Some Ty.UNIT);
    let mut bindings = ArrayList.new();
    for &{ .key = ref name, .value = ref local } in (
        &(@current Scope.Context)^.locals |> OrdMap.iter
    ) do (
        &mut bindings |> ArrayList.push_back(local^.binding);
    );
    let module_ty :: Ty = Ty.new_inferred(:Tuple Rc.new({
        .fields = (
            let mut fields = Tuple.new();
            for binding in &bindings |> ArrayList.iter do (
                &mut fields |> Tuple.add_named(
                    binding^^.name,
                    binding^^.ty,
                );
            );
            fields
        ),
    }));
    Rc.new({
        .shape = :Module {
            .body,
            .bindings,
        },
        .ty = check_expected(module_ty, .expected_ty, .span = body^.span),
        .span = body^.span,
    })
);

const compile_module = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let body = root
        |> AstHelpers.expect_single_child(:None);
    let expr = compile_module_body(body, .expected_ty);
    {
        .shape = :Expr expr^.shape,
        .ty = expr^.ty,
    }
);

{
    .compile_module_body,
    .core_syntax = include_ast impl_any_expr_syntax(
        "module",
        compile_module,
    ),
}
