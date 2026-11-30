use (import "./_common.ks").*;

() => (
    init_fn("print", @move (...) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let s = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            lock_output(() => (
                locked_output.write(&s);
            ));
            Value.UNIT
        )
    ));
    init_fn("prompt", @move (...) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let s = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            let result = std.io.input(&s |> RcStr.as_str);
            Value.new_inferred(
                :String RcStr.from_String(result),
                Ty.STRING,
            )
        )
    ));
)
