use (import "../_common.ks").*;

module:

const apply_fn = (
    f :: &Fn,
    args :: Args,
    .caller :: Span,
) -> Value => (
    with Scope.Context = Scope.new(.parent = :Some f^^.captured);
    pattern_match_and_inject_args(&f^^.args, args);
    eval(Lazy.force(&f^^.body, .span = caller))
);

const apply = (
    f :: &Value,
    args :: Args,
    .caller :: Span,
) -> Value => (
    let f_shape = f |> Value.ensure_inferred_or(() => (
        let diagnostic = {
            .severity = :Error,
            .source = :Interpreter,
            .span = caller,
            .message = () => (
                locked_output.write_str("Expected a function, got uninferred value");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ));
    match f_shape^ with (
        | :Fn ref f => apply_fn(f, args, .caller)
        | :NativeFn native => (
            native.@"impl"(args, .caller)
        )
        | _ => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span = caller,
                .message = () => (
                    locked_output.write_str("Expected a function, got ");
                    Value.print(f);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    )
);

const eval_apply_expr = (.expr, &{ .f = ref f_expr, .args = ref args_exprs }) => (
    let f = eval_place(f_expr);
    let args :: Args = Rc.new({
        .tuple = args_exprs |> Tuple.map_ref(eval),
    });
    apply(
        read_place(&f, .span = f_expr^^.span),
        args,
        .caller = expr^^.span,
    )
);
