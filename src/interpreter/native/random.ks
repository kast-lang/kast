use (import "./_common.ks").*;

() => (
    init_fn("random.gen_range", @move (fn_ty, .span = _) => (
        @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 2 then (
                panic("Expected 2 args");
            );
            let shape :: ValueShape = match (&fn_ty^.args.[0]
                |> Ty.ensure_inferred_or(() => (
                    panic("type not inferred")
                )))^ with (
                | :Int _ => (
                    let min = args.[0] |> expect_value.with_span.into_int;
                    let max = args.[1] |> expect_value.with_span.into_int;
                    :Int std.random.gen_range(.min, .max)
                )
                | :Float _ => (
                    let min = args.[0] |> expect_value.with_span.into_float;
                    let max = args.[1] |> expect_value.with_span.into_float;
                    :Float std.random.gen_range(.min, .max)
                )
            );
            Value.new_inferred(
                shape,
                fn_ty^.result,
            )
        )
    ));
)
