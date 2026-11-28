use (import "../_common.ks").*;

module:

const eval_place = (expr :: &PlaceExpr) -> Place => (
    let span = expr^^.span;
    let result = match expr^^.shape with (
        | :Temp ref expr => (
            Place.init(eval(expr))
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
        | :Const ref place => Lazy.force(place)^
        | :Field {
            .obj = ref obj,
            .field = ref field,
        } => (
            let obj = eval_place(obj);
            get_field(&obj, field, .span)^
        )
    );
    result
);
