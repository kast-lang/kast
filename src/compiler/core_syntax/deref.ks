use (import "./_common.ks").*;
use (import "./instantiate_template_impl.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let ref_expr = root |> AstHelpers.expect_single_child(:None);
    let ref_expr = compile[Expr](ref_expr, .expected_ty = :None);
    let cant_deref = () -> Never => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = ast^.span,
            .message = () => (
                locked_output.write_str("Type ");
                Ty.print(&ref_expr^.ty);
                locked_output.write_str(" can't be dereferenced");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    let ref_ty = &ref_expr^.ty |> Ty.ensure_inferred_or(() => (
        cant_deref() |> from_never
    ));
    let ty = match ref_ty^ with (
        | :Ref { .mutable = _, .referenced } => referenced
        | _ => cant_deref() |> from_never
    );
    let ty = check_expected(
        ty,
        .expected_ty,
        .span = ast^.span,
    );
    {
        .shape = :Place :Deref ref_expr,
        .ty,
    }
);

include_ast impl_any_expr_syntax(
    "deref",
    compile_impl,
)
