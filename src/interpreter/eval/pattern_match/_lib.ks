use (import "../_common.ks").*;

module:

const PatternMatchContext = @context newtype {
    .matched_binding :: (&Binding, Place) -> (),
};

const pattern_match = (pattern :: &Pattern, value :: Place) => (
    match pattern^^.shape with (
        | :Placeholder => ()
        | :Binding ref binding => (
            (@current PatternMatchContext).matched_binding(binding, value);
        )
        | :Ref {
            .mutable,
            .referenced = ref referenced,
        } => (
            let referenced_place = value
                |> claim(.span = pattern^^.span)
                |> expect_value.into_ref(.span = pattern^^.span);
            pattern_match(referenced, referenced_place);
        )
        | :Tuple { .fields = ref fields } => (
            for { member, field_pattern } in fields |> Tuple.iter do (
                let field_place = get_field(
                    &value,
                    member,
                    .span = field_pattern^^.span,
                );
                pattern_match(field_pattern, field_place^);
            );
        )
    );
);

const pattern_match_inject_context = () => {
    .matched_binding = (binding, value) => (
        let mut new_value = Place.uninitialized(.ty = value^.ty);
        claim_move(.from = value, .into = &mut new_value, .span = binding^^.span);
        Scope.inject_binding(binding, new_value);
    ),
};

const pattern_match_and_inject_bindings = (pattern :: &Pattern, value :: Place) => (
    with PatternMatchContext = pattern_match_inject_context();
    pattern_match(pattern, value);
);

const pattern_match_args = (arg_patterns :: &ArgPatterns, args :: Args) => (
    for { member, pattern } in &arg_patterns^^.tuple |> Tuple.iter do (
        let value = &args^.tuple
            |> Tuple.get_opt(member)
            |> Option.unwrap_or_else(() => (
                panic(''
                    args dont match pattern?
                    should be impossible since it compiled fine'')
            ));
        pattern_match(pattern, Place.init(value^));
    );
);

const pattern_match_and_inject_args = (arg_patterns :: &ArgPatterns, args :: Args) => (
    with PatternMatchContext = pattern_match_inject_context();
    pattern_match_args(arg_patterns, args);
);
