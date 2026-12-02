use (import "./_common.ks").*;

() => (
    init_fn("String.length", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let s = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            Value.new_inferred(
                :Int unsafe_cast(&s |> RcStr.length),
                fn_ty^.result,
            )
        )
    ));
    init_fn("String.concat", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let { a, b } = args^.tuple |> Tuple.unwrap_unnamed_2;
            let a = a |> expect_value.into_string(.span = caller);
            let b = b |> expect_value.into_string(.span = caller);
            Value.new_inferred(
                :String RcStr.from_String(format!("\(a)\(b)")),
                fn_ty^.result,
            )
        )
    ));
    init_fn("String.at", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let { s, i } = args^.tuple |> Tuple.unwrap_unnamed_2;
            let s = s |> expect_value.into_string(.span = caller);
            let i = i |> expect_value.into_int(.span = caller);
            let c = &s |> RcStr.at(unsafe_cast(i));
            Value.new_inferred(
                :Char c,
                fn_ty^.result,
            )
        )
    ));
    init_fn("String.substring", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let { s, offset, length } = args^.tuple |> Tuple.unwrap_unnamed_3;
            let s = s |> expect_value.into_string(.span = caller);
            let offset = offset |> expect_value.into_int(.span = caller);
            let length = length |> expect_value.into_int(.span = caller);
            Value.new_inferred(
                :String RcStr.substring(&s, unsafe_cast(offset), unsafe_cast(length)),
                fn_ty^.result,
            )
        )
    ));
    init_fn("String.iteri", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let s = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            let iter_fn = iter_fn_ty => construct_native_fn_value(
                .span = caller,
                .name = :None,
                iter_fn_ty,
                iter_fn_ty => (@move (args, .caller) => (
                    let consumer = args^.tuple |> Tuple.unwrap_unnamed_1;
                    let consumer_fn_ty = consumer^.ty
                        |> expect_ty.into_fn(.span = caller);
                    let consumer = consumer |> expect_value.into_fn(.span = caller);
                    for { i, c } in &s |> RcStr.iteri do (
                        let consumer_arg = construct_tuple_value(
                            .span = caller,
                            (&consumer_fn_ty^.args^.tuple^.fields
                                |> Tuple.get_unnamed(0))^,
                            (
                                let mut tuple = Tuple.new();
                                &mut tuple |> Tuple.add_unnamed(
                                    ty => Value.new_inferred(
                                        :Int unsafe_cast(i),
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
                        consumer.@"impl"(Args.new(Tuple.singleton(:None, consumer_arg)), .caller);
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
        @move (args :: Args, .caller :: Span) -> Value => (
            let s = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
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
