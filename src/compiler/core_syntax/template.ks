use (import "./_common.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let { args, body } = root
        |> AstHelpers.expect_two_children(:Some { "args", "body" });
    let args = compile_arg_patterns(args, .expected_ty = :None);
    let arg_types = args^.ty;
    let template :: Template = Rc.new({
        .captured = @current Scope.Context,
        .args,
        .body = body^,
        .instantiations = OrdMap.new(),
    });
    let ty = Ty.new_inferred(:Template Rc.new({ .args = arg_types }));
    {
        .shape = :Place :Const Lazy.new_forced(Place.init(Value.new_inferred(
            :Template template,
            ty,
        ))),
        .ty = check_expected(ty, .expected_ty, .span = ast^.span),
    }
);

include_ast impl_any_expr_syntax(
    "template",
    compile_impl,
)
