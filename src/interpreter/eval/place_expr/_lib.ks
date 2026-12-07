use (import "../_common.ks").*;

module:

const eval_place = (expr :: &PlaceExpr) -> Place => (
    let span = expr^^.span;
    let result = match expr^^.shape with (
        | :Temp ref expr => (
            Place.init(eval(expr))
        )
        | :Deref ref ref_expr => (
            eval(ref_expr)
                |> expect_value.into_ref(.span)
        )
        | :Binding ref binding => (
            Scope.get(binding, .span)
        )
        | :Scope ref expr => (
            with Scope.Context = Scope.new(
                .parent = :Some (@current Scope.Context),
            );
            eval_place(expr)
        )
        | :Const ref place => Lazy.force(place, .span)^
        | :Field {
            .obj = ref obj,
            .member,
        } => (
            let obj = eval_place(obj);
            get_field(&obj, member, .span)^
        )
    );
    result
);
