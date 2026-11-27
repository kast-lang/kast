use (import "./_common.ks").*;

const init_cmp_op = (name :: &str, f :: (IntValue, IntValue) -> Bool) => (
    let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
        if &args |> ArrayList.length != 2 then (
            panic("Expected 2 args");
        );
        let a = args.[0] |> expect_value.with_span.into_int;
        let b = args.[1] |> expect_value.with_span.into_int;
        let result = f(a, b);
        Rc.new({ .shape = :Bool result, .ty = Ty.BOOL })
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.INT);
            &mut args |> ArrayList.push_back(Ty.INT);
            args
        ),
        .result = Ty.BOOL,
    }));
    init_value(name, Rc.new({
        .shape = :NativeFn {
            .name = :Some RcStr.allocate(name),
            .@"impl",
        },
        .ty,
    }))
);

() => (
    init_cmp_op("<", (a, b) => a < b);
    init_cmp_op("<=", (a, b) => a <= b);
    init_cmp_op("==", (a, b) => a == b);
    init_cmp_op("!=", (a, b) => a != b);
    init_cmp_op(">=", (a, b) => a >= b);
    init_cmp_op(">", (a, b) => a > b);
)
