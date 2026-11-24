use (import "./_common.ks").*;

const compile_loop = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let body = root
        |> AstHelpers.expect_single_child(:None);
    let body = compile[Expr](body, .expected_ty = :Some Ty.UNIT);
    {
        .shape = :Expr :Loop body,
        .ty = expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred),
    }
);

include_ast impl_any_expr_syntax(
    "loop",
    compile_loop,
)
