use (import "./_common.ks").*;
use (import "./instantiate_template_impl.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let ty = expected_ty |> Option.unwrap_or(Ty.STRING);
    {
        .shape = :Expr :Const Lazy.new_forced(Place.init(Value.new_inferred(
            :String RcStr.from_String(format!("\(ast^.span.path)")),
            ty,
        ))),
        .ty,
    }
);

include_ast impl_any_expr_syntax(
    "__FILE__",
    compile_impl,
)
