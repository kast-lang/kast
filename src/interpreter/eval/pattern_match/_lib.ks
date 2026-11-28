use (import "../_common.ks").*;

module:

const PatternMatchContext = @context newtype {
    .matched_binding :: (&Binding, Place) -> (),
};

const pattern_match = (pattern :: &Pattern, value :: Place) => (
    match pattern^^.shape with (
        | :Binding ref binding => (
            (@current PatternMatchContext).matched_binding(binding, value);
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
    for { member, pattern } in &arg_patterns^.tuple |> Tuple.iter do (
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
