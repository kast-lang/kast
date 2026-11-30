use (import "./_common.ks").*;

const compile_fn_type = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
) -> TyExpr => (
    let args_ast = &root^.children
        |> Tuple.get_named(&RcStr.allocate("args"))
        |> Ast.unwrap_child_value;
    let result = &root^.children
        |> Tuple.get_named(&RcStr.allocate("result"))
        |> Ast.unwrap_child_group
        |> AstHelpers.expect_single_child(:None);
    let args_ast = args_ast |> AstHelpers.unwrap_optional("core:scope");
    let { :None, args } = parse_tuple[TyExpr](
        args_ast,
        .expected_ty = :Some Ty.TYPE,
        .auto_type = true,
        .get_ty = _ => Ty.TYPE,
    );
    let result = compile_ty_expr(result);
    Rc.new({
        .shape = :Fn { .args, .result },
        .span = ast^.span,
    })
);

include_ast impl_type_expr_syntax(
    "fn_type",
    compile_fn_type,
)
