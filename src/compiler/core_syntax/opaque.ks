use (import "./_common.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
) -> TyExpr => (
    let name = &root^.children
        |> Tuple.get_named_opt(&RcStr.allocate("name"))
        |> Option.map(name => name
            |> Ast.unwrap_child_group
            |> AstHelpers.expect_single_child(:None)
            |> AstHelpers.expect_string_literal);
    let ty :: OpaqueTy = {
        .id = Id.gen(),
        .name,
    };
    Rc.new({
        .shape = :Const Ty.new_inferred(:Opaque ty),
        .span = ast^.span,
    })
);

include_ast impl_type_expr_syntax(
    "opaque",
    compile_impl,
)
