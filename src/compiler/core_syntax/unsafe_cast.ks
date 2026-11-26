use (import "./_common.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let expr = root
        |> AstHelpers.expect_single_child(:None);
    let expr = compile[Expr](expr, .expected_ty = :None);
    let expected_ty = expected_ty |> Option.unwrap_or_else(() => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = ast^.span,
            .message = () => (
                locked_output.write_str("Could not infer cast target type");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ));
    {
        .shape = :Expr :UnsafeCast expr,
        .ty = expected_ty,
    }
);

include_ast impl_any_expr_syntax(
    "unsafe_cast",
    compile_impl,
)
