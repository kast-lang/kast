use (import "./_common.ks").*;

const init_debug_print = () => (
    init_fn("debug.print", @move (fn_ty, .span) => (
        @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            lock_output(() => (
                for arg in args |> ArrayList.into_iter do (
                    Value.print(&arg.0);
                );
            ));
            Value.UNIT
        )
    ))
);

() => (
    init_debug_print();
)
