use (import "./_common.ks").*;

const init_print = () => (
    let name = "print";
    let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
        if &args |> ArrayList.length != 1 then (
            panic("Expected 1 arg");
        );
        let s = args.[0] |> expect_value.with_span.into_string;
        lock_output(() => (
            locked_output.write(&s);
        ));
        Value.UNIT
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.STRING);
            args
        ),
        .result = Ty.UNIT,
    }));
    init_value(name, Rc.new({
        .shape = :NativeFn {
            .name = :Some RcStr.allocate(name),
            .@"impl",
        },
        .ty,
    }))
);

const init_prompt = () => (
    let name = "prompt";
    let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
        if &args |> ArrayList.length != 1 then (
            panic("Expected 1 arg");
        );
        let s = args.[0] |> expect_value.with_span.into_string;
        let result = std.io.input(&s |> RcStr.as_str);
        Rc.new({
            .shape = :String RcStr.from_String(result),
            .ty = Ty.STRING,
        })
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.STRING);
            args
        ),
        .result = Ty.STRING,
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
    init_print();
    init_prompt();
)
