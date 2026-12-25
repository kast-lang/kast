use (import "./_common.ks").*;

const compile_native = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let ty = match expected_ty with (
        | :Some ty => ty
        | :None => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str("Could not infer native expr type");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    );
    let native_expr :: &Ast.t = root
        |> AstHelpers.expect_single_child(:None);
    let parts = with_return (
        let mut parts = ArrayList.new();
        match native_expr^.shape^ with (
            | :Token { .shape = ref shape, ... } => (
                if shape^^ is :String { .contents, ... } then (
                    &mut parts |> ArrayList.push_back(:Raw contents);
                    return parts;
                );
            )
            | :InterpolatedString { .parts = ref ast_parts, ... } => (
                for ast_part in ast_parts |> ArrayList.iter do (
                    match ast_part^ with (
                        | :Content { .contents, ... } => (
                            &mut parts |> ArrayList.push_back(:Raw contents);
                        )
                        | :Interpolated {
                            .open = _,
                            .close = _,
                            .ast = ref ast,
                            .ignored_trailing_tokens = _,
                        } => (
                            let expr = compile[Expr](ast, .expected_ty = :None);
                            &mut parts |> ArrayList.push_back(:Interpolated expr);
                        )
                    );
                );
                return parts;
            )
        );
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = native_expr^.span,
            .message = () => (
                locked_output.write_str("@native expr expected (interpolated) string");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    {
        .shape = :Expr :Native { .parts },
        .ty,
    }
);

include_ast impl_any_expr_syntax(
    "native",
    compile_native,
)
