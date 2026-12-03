use (import "./_common.ks").*;
use (import "./instantiate_template_impl.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let template = &root^.children
        |> Tuple.get_named(&RcStr.allocate("template"))
        |> Ast.unwrap_child_value;
    let args = &root^.children
        |> Tuple.get_named(&RcStr.allocate("args"))
        |> Ast.unwrap_child_group
        |> AstHelpers.expect_single_child(:None);
    let template = eval_ast(template, .expected_ty = :None)
        |> Interpreter.expect_value.into_template(.span = template^.span);
    let { _, args } = parse_tuple[Expr](
        args,
        .expected_ty = :Some template^.args^.ty^.combined_ty,
        .auto_type = false,
        .get_ty = expr => expr^^.ty,
    );
    let args = args |> Tuple.map(expr => Interpreter.eval(&expr));
    let { .ty, .place } = instantiate_template(
        template,
        Rc.new({ .tuple = args }),
        .span = ast^.span,
    );
    {
        .shape = :Place :Const place,
        .ty,
    }
);

include_ast impl_any_expr_syntax(
    "instantiate_template",
    compile_impl,
)
