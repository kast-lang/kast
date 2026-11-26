use (import "./_common.ks").*;

const compile_type = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
) -> TyExpr => (
    if &root^.children |> Tuple.get_named_opt(&RcStr.allocate("expr")) is :Some expr then (
        let expr = expr
            |> Ast.unwrap_child_group
            |> AstHelpers.expect_single_child(:None);
        compile_type_expr(expr)
    ) else (
        Rc.new({
            .shape = :Const Ty.TYPE,
            .span = ast^.span,
        })
    )
);

include_ast impl_type_expr_syntax(
    "type",
    compile_type,
)
