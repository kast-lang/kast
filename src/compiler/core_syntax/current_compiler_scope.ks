use (import "./_common.ks").*;
use (import "./instantiate_template_impl.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let ty = check_expected(Ty.COMPILER_SCOPE, .expected_ty, .span = ast^.span);
    {
        .shape = :Expr :Const Lazy.new_forced(Place.init(Value.new_inferred(
            :CompilerScope (@current Scope.Context),
            ty,
        ))),
        .ty,
    }
);

include_ast impl_any_expr_syntax(
    "current_compiler_scope",
    compile_impl,
)
