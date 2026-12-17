use (import "./_common.ks").*;
use (import "./fn.ks").parse_fn_signature;

module:

const auto_instantiate_place_expr = (
    expr :: PlaceExpr,
) -> PlaceExpr => with_return (
    if &expr^.ty |> Ty.inferred_opt is :Some &(:Template _) then (
        let place = Interpreter.eval_place(&expr);
        let { .place, .ty } = auto_instantiate(place, .span = expr^.span);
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
    .span :: Span,
) -> { .place :: Lazy.t[Place], .ty :: Ty } => with_return (
    unwindable stop_autoinstantiate (
        if place^.state is :Occupied ref value then (
            let value_shape = value |> Value.ensure_inferred_or(() => (
                unwind stop_autoinstantiate ()
            ));
            if value_shape^ is :Template template then (
                let args = Rc.new({
                    .tuple = &template^.args^.tuple |> Tuple.map_ref(
                        (arg_pattern :: &Pattern) -> Value => (
                            Value.new_not_inferred(arg_pattern^^.ty)
                        ),
                    ),
                });
                return instantiate_template(template, args, .span);
            );
        );
    );
    { .place = Lazy.new_forced(place), .ty = place^.ty }
);

const instantiate_template = (
    mut template :: Template,
    args :: Args,
    .span :: Span,
) -> { .place :: Lazy.t[Place], .ty :: Ty } => (
    let pattern_match_args = @move () => (
        Interpreter.pattern_match_args(
            &template^.args,
            args,
            (member, place) => {
                .failed_to_match = () => (
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Compiler,
                        .span,
                        .message = () => (
                            locked_output.write_str(
                                "Failed to match template argument "
                            );
                            Tuple.Member.print(&member);
                            locked_output.write_str(" with value ");
                            Place.print(&place);
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                ),
                .matched_binding = Scope.inject_const_place,
            }
        );
    );
    let place = Lazy.new(@move () => with_return (
        let mut place = unwindable check_already_instantiated (
            let prepare_place = () => (
                Place.uninitialized(.ty = Ty.new_not_inferred())
            );
            with InferenceCompletion.Context = {
                .handle_not_inferred = () => (
                    # TODO actually we do want to cache even uninferred instantiations
                    unwind check_already_instantiated prepare_place();
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Compiler,
                        .span,
                        .message = () => (
                            locked_output.write_str(
                                "Could not infer template arguments"
                            );
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                ),
            };
            InferenceCompletion.complete_args(&args);
            if &template^.instantiations
                |> OrdMap.get(&args) is :Some instantiated then (
                return instantiated^;
            );
            let place = prepare_place();
            &mut template^.instantiations |> OrdMap.add(args, place);
            place
        );
        let value = (
            with Scope.Context = Scope.new(
                .parent = :Some template^.captured,
                .recursive = false,
            );
            Diagnostic.add_context!(.span, @move () => (
                locked_output.write_str("while instantiating ");
                Template.print(&template);
                locked_output.write_str("[");
                Args.print(&args);
                locked_output.write_str("]");
            ));
            pattern_match_args();
            eval_ast(&template^.body, .expected_ty = :Some place^.ty)
        );
        Interpreter.assign_place(&mut place, value);
        place
    ));
    with_return (
        if template^.body.shape^ is :Rule { .rule = ref rule, .root = ref root } then (
            if &rule^^.name |> RcStr.as_str == "core:fn" then (
                with Scope.Context = Scope.new(
                    .parent = :Some template^.captured,
                    .recursive = false,
                );
                pattern_match_args();
                let { .fn_ty, .arg_patterns = _ } = parse_fn_signature(
                    &template^.body,
                    .root,
                    .expected_fn_ty = :None,
                );
                return { .ty = Ty.new_inferred(:Fn fn_ty), .place };
            );
        );
        { .ty = Lazy.force(&place, .span)^^.ty, .place }
    )
);
