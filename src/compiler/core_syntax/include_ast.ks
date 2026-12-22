use (import "./_common.ks").*;

const compile_impl = [K] (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> K => (
    let expr_ast = root
        |> AstHelpers.expect_single_child(:None);
    let ast = eval_ast(expr_ast, .expected_ty = :Some Ty.AST)
        |> Interpreter.expect_value.into_ast(.span = expr_ast^.span);
    compile[K](&ast, .expected_ty)
);

(:: CoreSyntax) {
    .name = "include_ast",
    .compile = {
        .any_expr = compile_impl[AnyExpr],
        .expr = compile_impl[Expr],
        .place_expr = compile_impl[PlaceExpr],
        .ty_expr = compile_impl[TyExpr],
        .assignee = compile_impl[Assignee],
        .pattern = compile_impl[Pattern],
    },
}
