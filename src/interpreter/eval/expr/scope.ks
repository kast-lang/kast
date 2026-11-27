use (import "../_common.ks").*;

(.expr, body) => (
    with Scope.Context = Scope.new(
        .parent = :Some (@current Scope.Context),
    );
    eval(body)
)
