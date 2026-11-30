use (import "./_common.ks").*;
use (import "./instantiate_template_impl.ks").*;

const compile_apply = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let f_ast = &root^.children
        |> Tuple.get_named(&RcStr.allocate("f"))
        |> Ast.unwrap_child_value;
    let args_ast = &root^.children
        |> Tuple.get_unnamed(0)
        |> Ast.unwrap_child_group
        |> AstHelpers.expect_single_child(:Some "args");
    let f = compile[PlaceExpr](f_ast, .expected_ty = :None)
        |> auto_instantiate_place_expr;
    let f_ty = &f^.ty |> Ty.ensure_inferred_or(() => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = f_ast^.span,
            .message = () => (
                locked_output.write_str("Could not infer the type of callable");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ));
    let f_ty = match f_ty^ with (
        | :Fn ref ty => ty
        | _ => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = f_ast^.span,
                .message = () => (
                    locked_output.write_str("Expected a fn, got ");
                    Ty.print(&f^.ty);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    );
    let { _, args } = parse_tuple[Expr](
        args_ast,
        .expected_ty = :Some f_ty^^.args^.combined_ty,
        .auto_type = false,
        .get_ty = expr => expr^^.ty,
    );
    {
        .shape = :Expr :Apply { .f, .args },
        .ty = check_expected(f_ty^^.result, .expected_ty, .span = ast^.span),
    }
);

include_ast impl_any_expr_syntax(
    "apply",
    compile_apply,
)
