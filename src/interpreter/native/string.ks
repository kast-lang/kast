use (import "./_common.ks").*;

const init_parse = () => (
    let name = "parse";
    let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
        if &args |> ArrayList.length != 1 then (
            panic("Expected 1 arg");
        );
        let s = args.[0] |> expect_value.with_span.into_string;
        let result = parse(&s |> RcStr.as_str);
        Rc.new({
            .shape = :Int result,
            .ty = Ty.INT,
        })
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.STRING);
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
    init_parse();
)
