use (import "./_common.ks").*;

const init_op = (name :: &str, f :: (IntValue, IntValue) -> IntValue) => (
    init_fn(name, @move (fn_ty, .span) => (
        @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 2 then (
                panic("Expected 2 args");
            );
            let a = args.[0] |> expect_value.with_span.into_int;
            let b = args.[1] |> expect_value.with_span.into_int;
            let result = f(a, b);
            Rc.new({ .shape = :Int result, .ty = fn_ty^.result })
        )
    ));
);

() => (
    init_op("+", (a, b) => a + b);
    init_op("-", (a, b) => a - b);
    init_op("*", (a, b) => a * b);
    init_op("/", (a, b) => a / b);
    init_op("%", (a, b) => a % b);
)
