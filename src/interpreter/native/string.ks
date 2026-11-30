use (import "./_common.ks").*;

const span :: Span = Span.beginning_of(:Special RcStr.allocate(__FILE__));

() => (
    init_fn("String.length", @move (fn_ty, .span = _) => (
        @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 1 then (
                panic("Expected 1 arg");
            );
            let s = args.[0] |> expect_value.with_span.into_string;
            Value.new_inferred(
                :Int (@native "\(&s |> RcStr.length)"),
                fn_ty^.result,
            )
        )
    ));
    init_fn("String.at", @move (fn_ty, .span = _) => (
        @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 2 then (
                panic("Expected 2 args");
            );
            let s = args.[0] |> expect_value.with_span.into_string;
            let i = args.[1] |> expect_value.with_span.into_int;
            let c = &s |> RcStr.at(@native "\(i)");
            Value.new_inferred(
                :Char c,
                fn_ty^.result,
            )
        )
    ));
    init_fn("String.iteri", @move (fn_ty, .span = _) => (
        @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 1 then (
                panic("Expected 1 arg");
            );
            let s = args.[0] |> expect_value.with_span.into_string;
            let iter_fn = iter_fn_ty => construct_native_fn_value(
                .span = caller,
                .name = :None,
                iter_fn_ty,
                iter_fn_ty => (@move (args, .caller) => (
                    if &args |> ArrayList.length != 1 then (
                        panic("Expected 1 arg");
                    );
                    let consumer = args.[0];
                    let consumer_fn_ty = consumer.0^.ty
                        |> expect_ty.into_fn(.span = caller);
                    let consumer = consumer |> expect_value.with_span.into_fn;
                    for { i, c } in &s |> RcStr.iteri do (
                        let consumer_arg = construct_tuple_value(
                            .span,
                            consumer_fn_ty^.args.[0],
                            (
                                let mut tuple = Tuple.new();
                                &mut tuple |> Tuple.add_unnamed(
                                    ty => Value.new_inferred(
                                        :Int (@native "\(i)"),
                                        ty,
                                    )
                                );
                                &mut tuple |> Tuple.add_unnamed(
                                    ty => Value.new_inferred(
                                        :Char c,
                                        ty,
                                    )
                                );
                                tuple
                            ),
                        );
                        let mut consumer_args = ArrayList.with_capacity(1);
                        &mut consumer_args |> ArrayList.push_back({
                            consumer_arg,
                            .span,
                        });
                        consumer.@"impl"(consumer_args, .caller);
                    );
                    Value.new_inferred(
                        :Unit,
                        Ty.UNIT,
                    )
                )),
            );
            construct_tuple_value(
                .span = caller,
                fn_ty^.result,
                Tuple.singleton(
                    :Some RcStr.allocate("iter"),
                    iter_fn,
                )
            )
        )
    ));
    init_fn("parse", @move (fn_ty, .span = _) => (
        @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 1 then (
                panic("Expected 1 arg");
            );
            let s = args.[0] |> expect_value.with_span.into_string;
            let s = &s |> RcStr.as_str;
            let shape :: ValueShape = match (&fn_ty^.result
                |> Ty.ensure_inferred_or(() => (
                    panic("type not inferred")
                )))^ with (
                | :Bool => :Bool (
                    if s == "true" then (
                        true
                    ) else if s == "false" then (
                        false
                    ) else (
                        panic("tried parsing bool, expected true/false")
                    )
                )
                | :Int _ => :Int parse(s)
                | :Float _ => :Float parse(s)
            );
            Value.new_inferred(
                shape,
                fn_ty^.result,
            )
        )
    ));
)
