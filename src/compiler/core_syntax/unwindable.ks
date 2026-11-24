use (import "./_common.ks").*;

const compile_unwindable = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let { token, body } = root
        |> AstHelpers.expect_two_children(:Some {
            "token",
            "body",
        });
    let result_ty = expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred);
    let token_ty = Ty.new_inferred(
        :UnwindToken result_ty
    );
    let token = compile[Pattern](token, .expected_ty = :Some token_ty);
    with Scope.Context = Scope.new(
        .parent = :Some (@current Scope.Context),
        .recursive = false,
    );
    Scope.inject_pattern_bindings(&token);
    let body = compile[Expr](body, .expected_ty = :Some result_ty);
    {
        .shape = :Expr :Unwindable {
            .token,
            .body,
        },
        .ty = result_ty,
    }
);

include_ast impl_any_expr_syntax(
    "unwindable",
    compile_unwindable,
)
