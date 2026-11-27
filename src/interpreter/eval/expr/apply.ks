use (import "../_common.ks").*;

const apply = (
    f :: Value,
    args :: ArrayList.t[ValueWithSpan],
    .caller :: Span,
) -> Value => (
    match f^.shape with (
        | :Fn ref f => (
            with Scope.Context = Scope.new(.parent = :Some (@current Scope.Context));
            let args_len = &args |> ArrayList.length;
            let expected_args_len = &f^.args |> ArrayList.length;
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
                let arg_pattern = &f^.args |> ArrayList.at(i);
                pattern_match_and_inject_bindings(arg_pattern, Place.init(arg));
            );
            eval(Lazy.force(&f^.body))
        )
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
                    Value.print(&f);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    )
);

(.expr, &{ .f = ref f_expr, .args = ref args_exprs }) => (
    let f = eval(f_expr);
    let mut args = ArrayList.new();
    for arg in args_exprs |> ArrayList.iter do (
        &mut args |> ArrayList.push_back({ eval(arg), .span = arg^^.span });
    );
    apply(f, args, .caller = expr^^.span)
)
