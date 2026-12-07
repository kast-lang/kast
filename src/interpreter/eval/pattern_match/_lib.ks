use (import "../_common.ks").*;

module:

const PatternMatchContextT = newtype {
    .failed_to_match :: () -> Never,
    .matched_binding :: (&Binding, Place) -> (),
};
const PatternMatchContext = @context PatternMatchContextT;

const match_binding = (binding :: &Binding, value :: Place) => (
    let mut new_value = Place.uninitialized(.ty = value^.ty);
    claim_move(.from = value, .into = &mut new_value, .span = binding^^.span);
    Scope.inject_binding(binding, new_value);
);

const pattern_match = (pattern :: &Pattern, value :: Place) => (
    match pattern^^.shape with (
        | :Placeholder => ()
        | :Binding ref binding => (
            (@current PatternMatchContext).matched_binding(binding, value);
        )
        | :ByRef {
            .binding = ref binding,
            .mutable,
        } => (
            # TODO matched_binding should take value instead of place? maybe
            let value = Place.init(Value.new_inferred(:Ref value, binding^^.ty));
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
        | :Variant { .label = ref label, .data = ref data_pattern } => (
            let value = &value
                |> read_place(.span = pattern^^.span)
                |> expect_value.as_variant(.span = pattern^^.span);
            if value^.label != label^ then (
                (@current PatternMatchContext).failed_to_match();
            );
            if data_pattern^ is :Some ref data_pattern then (
                let data = value^.data |> Option.unwrap_or_else(() => (
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Interpreter,
                        .span = pattern^^.span,
                        .message = () => (
                            locked_output.write_str("Variant pattern expected data");
                            locked_output.write_str(", but value is just ");
                            VariantValue.print(value);
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                ));
                pattern_match(data_pattern, data);
            );
        )
    );
);

const pattern_match_and_inject_bindings = (pattern :: &Pattern, value :: Place) => (
    with PatternMatchContext = {
        .failed_to_match = () => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span = pattern^^.span,
                .message = () => (
                    locked_output.write_str("failed to match ");
                    Place.print(&value);
                    locked_output.write_str(" against the pattern");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
        .matched_binding = match_binding,
    };
    pattern_match(pattern, value);
);

const pattern_match_args = (
    arg_patterns :: &ArgPatterns,
    args :: Args,
    member_context :: (Tuple.Member, Place) -> PatternMatchContextT,
) => (
    for { member, pattern } in &arg_patterns^^.tuple |> Tuple.iter do (
        let value = &args^.tuple
            |> Tuple.get_opt(member)
            |> Option.unwrap_or_else(() => (
                panic(''
                    args dont match pattern?
                    should be impossible since it compiled fine'')
            ));
        let place = Place.init(value^);
        with PatternMatchContext = member_context(member, place);
        pattern_match(pattern, place);
    );
);

const pattern_match_and_inject_args = (arg_patterns :: &ArgPatterns, args :: Args) => (
    pattern_match_args(arg_patterns, args, (member, place) => {
        .failed_to_match = () => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span = arg_patterns^^.span,
                .message = () => (
                    locked_output.write_str("failed to match arg ");
                    Tuple.Member.print(&member);
                    locked_output.write_str(" with value ");
                    Place.print(&place);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
        .matched_binding = match_binding,
    });
);
