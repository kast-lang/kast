use (import "./_common.ks").*;

() => (
    init_fn("random.gen_range", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let { min, max } = args^.tuple |> Tuple.unwrap_unnamed_2;
            let shape :: ValueShape = match (&fn_ty^.args^.tuple^.fields
                |> Tuple.get_unnamed(0)
                |> Ty.ensure_inferred_or(() => (
                    panic("type not inferred")
                )))^ with (
                | :Int _ => (
                    let min = min |> expect_value.into_int(.span = caller);
                    let max = max |> expect_value.into_int(.span = caller);
                    :Int std.random.gen_range(.min, .max)
                )
                | :Float _ => (
                    let min = min |> expect_value.into_float(.span = caller);
                    let max = max |> expect_value.into_float(.span = caller);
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
