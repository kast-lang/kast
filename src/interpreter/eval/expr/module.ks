use (import "../_common.ks").*;

(.expr, module_expr) => (
    with Scope.Context = Scope.new(
        .parent = :Some (@current Scope.Context),
    );
    eval(&module_expr^.body);
    let mut fields = Tuple.new();
    for binding in &module_expr^.bindings |> ArrayList.iter do (
        &mut fields |> Tuple.add_named(
            binding^^.name,
            Scope.get(binding, .span = binding^^.span),
        );
    );
    Rc.new({
        .shape = :Tuple {
            .fields,
        },
        .ty = expr^^.ty,
    })
)
