use (import "./_common.ks").*;
use (import "./fn.ks").parse_fn_signature;

const instantiate_template = (
    mut template :: Template,
    args :: Args,
) -> { .place :: Lazy.t[Place], .ty :: Ty } => (
    let place = Lazy.new(@move () => with_return (
        # TODO complete inference of args
        if &template^.instantiations |> OrdMap.get(&args) is :Some instantiated then (
            return instantiated^;
        );
        let mut place = Place.uninitialized(.ty = Ty.new_not_inferred());
        &mut template^.instantiations |> OrdMap.add(args, place);
        let value = (
            with Scope.Context = Scope.new(
                .parent = :Some (@current Scope.Context),
                .recursive = false,
            );
            (
                with Interpreter.PatternMatchContext = {
                    .matched_binding = Scope.inject_const_place,
                };
                Interpreter.pattern_match_args(&template^.args, args);
            );
            eval_ast(&template^.body, .expected_ty = :Some place^.ty)
        );
        Interpreter.assign_place(&mut place, value);
        place
    ));
    with_return (
        if template^.body.shape^ is :Rule { .rule = ref rule, .root = ref root } then (
            if &rule^^.name |> RcStr.as_str == "core:fn" then (
                with Scope.Context = Scope.new(
                    .parent = :Some (@current Scope.Context),
                    .recursive = false,
                );
                (
                    with Interpreter.PatternMatchContext = {
                        .matched_binding = Scope.inject_const_place,
                    };
                    Interpreter.pattern_match_args(&template^.args, args);
                );
                let { .fn_ty, .arg_patterns = _ } = parse_fn_signature(
                    &template^.body,
                    .root,
                    .expected_fn_ty = :None,
                );
                return { .ty = Ty.new_inferred(:Fn fn_ty), .place };
            );
        );
        { .ty = Lazy.force(&place)^^.ty, .place }
    )
);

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
        .expected_ty = :Some template^.args.ty^.combined_ty,
        .auto_type = false,
        .get_ty = expr => expr^^.ty,
    );
    let args = args |> Tuple.map(expr => Interpreter.eval(&expr));
    let { .ty, .place } = instantiate_template(template, Rc.new({ .tuple = args }));
    {
        .shape = :Place :Const place,
        .ty,
    }
);

include_ast impl_any_expr_syntax(
    "instantiate_template",
    compile_impl,
)
