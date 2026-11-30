use (import "../_common.ks").*;

(.expr, &{
    .token = ref token,
    .body = ref body,
}) => (
    unwindable raw_token (
        with Scope.Context = Scope.new(
            .parent = :Some (@current Scope.Context),
        );
        pattern_match_and_inject_bindings(
            token,
            Place.init(Value.new_inferred(
                :UnwindToken {
                    .id = Id.gen(),
                    .raw = raw_token,
                },
                token^^.ty,
            )),
        );
        eval(body)
    )
)
