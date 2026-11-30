use (import "../_common.ks").*;

module:

const apply_fn = (
    f :: &Fn,
    args :: ArrayList.t[ValueWithSpan],
    .caller :: Span,
) -> Value => (
    with Scope.Context = Scope.new(.parent = :Some (@current Scope.Context));
    let args_len = &args |> ArrayList.length;
    let expected_args_len = &f^^.args |> ArrayList.length;
    if args_len != expected_args_len then (
        let diagnostic = {
            .severity = :Error,
            .source = :Interpreter,
            .span = caller,
            .message = () => (
                locked_output.write_str("Expected ");
                locked_output.write_str(&to_string(expected_args_len) |> as_str);
                locked_output.write_str(" args, got ");
                locked_output.write_str(&to_string(args_len) |> as_str);
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    for i in 0..args_len do (
        let { arg, .span = arg_span } = (&args |> ArrayList.at(i))^;
        let arg_pattern = &f^^.args |> ArrayList.at(i);
        pattern_match_and_inject_bindings(arg_pattern, Place.init(arg));
    );
    eval(Lazy.force(&f^^.body))
);

const apply = (
    f :: &Value,
    args :: ArrayList.t[ValueWithSpan],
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
    let mut args = ArrayList.new();
    for arg in args_exprs |> ArrayList.iter do (
        &mut args |> ArrayList.push_back({ eval(arg), .span = arg^^.span });
    );
    apply(
        read_place(&f, .span = f_expr^^.span),
        args,
        .caller = expr^^.span,
    )
);
