use (import "./_common.ks").*;

const init_debug_print = () => (
    let name = "debug.print";
    let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
        lock_output(() => (
            for arg in args |> ArrayList.into_iter do (
                Value.print(&arg.0);
            );
        ));
        Value.UNIT
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.INT);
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

() => (
    init_debug_print();
)
