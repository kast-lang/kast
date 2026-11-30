use (import "./_common.ks").*;
use (import "./fn.ks").parse_fn_signature;

module:

const auto_instantiate_place_expr = (
    expr :: PlaceExpr,
) -> PlaceExpr => with_return (
    if &expr^.ty |> Ty.inferred_opt is :Some &(:Template _) then (
        let place = Interpreter.eval_place(&expr);
        let { .place, .ty } = auto_instantiate(place);
        return Rc.new({
            .shape = :Const place,
            .span = expr^.span,
            .ty,
        });
    );
    expr
);

const auto_instantiate = (
    place :: Place,
) -> { .place :: Lazy.t[Place], .ty :: Ty } => with_return (
    unwindable stop_autoinstantiate (
        if place^.state is :Occupied ref value then (
            let value_shape = value |> Value.ensure_inferred_or(() => (
                unwind stop_autoinstantiate ()
            ));
            if value_shape^ is :Template template then (
                let args = Rc.new({
                    .tuple = &template^.args.tuple |> Tuple.map_ref(
                        (arg_pattern :: &Pattern) -> Value => (
                            let arg_ty_shape = &arg_pattern^^.ty
                                |> Ty.ensure_inferred_or(() => (
                                    unwind stop_autoinstantiate ()
                                ));
                            if arg_ty_shape^ is :Type then (
                                Value.new_inferred(
                                    :Type Ty.new_not_inferred(),
                                    arg_pattern^^.ty,
                                )
                            ) else (
                                unwind stop_autoinstantiate ()
                            )
                        ),
                    ),
                });
                return instantiate_template(template, args);
            );
        );
    );
    { .place = Lazy.new_forced(place), .ty = place^.ty }
);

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
