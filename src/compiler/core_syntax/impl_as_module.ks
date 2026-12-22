use (import "./_common.ks").*;
use (import "./module.ks").compile_module_body;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let { value, @"impl" } = root
        |> AstHelpers.expect_two_children(:Some {
            "value",
            "impl",
        });
    let value = eval_ast(value, .expected_ty = :None);
    let @"impl" = @"impl"^;
    let mod = Lazy.new(@move () => (
        &compile_module_body(&@"impl", .expected_ty = :None)
            |> Interpreter.eval
            |> Place.init
    ));
    Log.debug_fn(() => (
        locked_output.write_str("impl ");
        Value.print(&value);
        locked_output.write_str(" as module at ");
        Span.print(&ast^.span);
    ));
    # TODO check existing
    &mut (@current Interpreter.StateContext)^.impl_as_module |> OrdMap.add(value, mod);
    {
        .shape = :Expr :Const Lazy.new_forced(Place.init(Value.UNIT)),
        .ty = check_expected(
            Ty.UNIT,
            .expected_ty,
            .span = ast^.span,
        ),
    }
);

include_ast impl_any_expr_syntax(
    "impl_as_module",
    compile_impl,
)
