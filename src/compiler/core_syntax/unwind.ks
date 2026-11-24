use (import "./_common.ks").*;

const compile_unwind = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let { token_ast, value } = root
        |> AstHelpers.expect_two_children(:Some {
            "token",
            "value",
        });
    let token = compile[Expr](token_ast, .expected_ty = :None);
    let token_ty = &token^.ty |> Ty.ensure_inferred_or(() => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = token_ast^.span,
            .message = () => (
                locked_output.write_str("Failed to infer type of unwind token");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ));
    let result_ty = match token_ty^ with (
        | :UnwindToken result => result
        | _ => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = token_ast^.span,
                .message = () => (
                    locked_output.write_str("Expected unwind token, got ");
                    Ty.print(&token^.ty);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    );
    let value = compile[Expr](value, .expected_ty = :Some result_ty);
    {
        .shape = :Expr :Unwind {
            .token,
            .value,
        },
        .ty = unreachable_ty(.expected_ty),
    }
);

include_ast impl_any_expr_syntax(
    "unwind",
    compile_unwind,
)
