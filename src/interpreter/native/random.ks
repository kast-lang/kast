use (import "./_common.ks").*;

const init_gen_range = () => (
    let name = "random.gen_range";
    let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
        if &args |> ArrayList.length != 2 then (
            panic("Expected 2 args");
        );
        let min = args.[0] |> expect_value.with_span.into_int;
        let max = args.[1] |> expect_value.with_span.into_int;
        let result = std.random.gen_range(.min, .max);
        Rc.new({
            .shape = :Int result,
            .ty = Ty.INT,
        })
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.INT);
            &mut args |> ArrayList.push_back(Ty.INT);
            args
        ),
        .result = Ty.INT,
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
    init_gen_range();
)
