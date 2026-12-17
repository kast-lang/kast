use (import "./_common.ks").*;

const init_debug_print = () => (
    init_fn("debug.print", @move (fn_ty, .span) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            with Output = (@current Stderr);
            lock_output(() => (
                Tuple.print(
                    &args^.tuple,
                    .open = "",
                    .close = "",
                    .delimiter = ",",
                    .before_field_name = ".",
                    .after_field_name = " = ",
                    .print_value = Value.print,
                    .trailing_delimiter = false,
                    .multiline = false,
                );
            ));
            Value.UNIT
        )
    ))
);

() => (
    init_debug_print();
)
