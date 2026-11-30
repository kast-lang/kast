use (import "./_common.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let expr = root
        |> AstHelpers.expect_single_child(:None);
    let value = eval_ast(expr, .expected_ty);
    let place = Place.init(value);
    let ty = place^.ty;
    let place = Lazy.new_forced(place);
    {
        .shape = :Place :Const place,
        .ty,
    }
);

include_ast impl_any_expr_syntax(
    "comptime_eval",
    compile_impl,
)
