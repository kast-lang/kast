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

const pattern_match_and_inject_bindings = (pattern :: &Pattern, value :: Place) => (
    let span = pattern^^.span;
    with PatternMatchContext = {
        .matched_binding = (binding, value) => (
            let mut new_value = Place.uninitialized(.ty = value^.ty);
            claim_move(.from = value, .into = &mut new_value, .span);
            Scope.inject_binding(binding, new_value);
        )
    };
    pattern_match(pattern, value);
);
