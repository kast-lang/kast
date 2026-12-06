use (import "./_common.ks").*;

() => (
    init_fn("ArrayList.new", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            Value.new_inferred(
                :ArrayList ArrayList.new(),
                fn_ty^.result,
            )
        )
    ));
    init_fn("ArrayList.length", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let list = args^.tuple |> Tuple.unwrap_unnamed_1;
            let list = list
                |> expect_value.into_ref(.span = caller);
            let list = &list
                |> read_place(.span = caller)
                |> expect_value.as_array_list(.span = caller);
            Value.new_inferred(
                :Int unsafe_cast(ArrayList.length(list)),
                fn_ty^.result,
            )
        )
    ));
    init_fn("ArrayList.at", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let { list, index } = args^.tuple |> Tuple.unwrap_unnamed_2;
            let list = list
                |> expect_value.into_ref(.span = caller);
            let list = &list
                |> read_place(.span = caller)
                |> expect_value.as_array_list(.span = caller);
            let index = index
                |> expect_value.into_int(.span = caller);
            let place = list^.[unsafe_cast(index)];
            Value.new_inferred(
                :Ref place,
                fn_ty^.result,
            )
        )
    ));
    init_fn("ArrayList.push_back", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let { list, value } = args^.tuple |> Tuple.unwrap_unnamed_2;
            let list = list
                |> expect_value.into_ref(.span = caller);
            let list :: &ArrayListValue = &list
                |> read_place(.span = caller)
                |> expect_value.as_array_list(.span = caller);
            # TODO casting & into &mut
            let list :: &mut ArrayListValue = unsafe_cast(list);
            list |> ArrayList.push_back(Place.init(value));
            Value.UNIT
        )
    ));
    init_fn("ArrayList.pop_back", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let list = args^.tuple |> Tuple.unwrap_unnamed_1;
            let list = list
                |> expect_value.into_ref(.span = caller);
            let list :: &ArrayListValue = &list
                |> read_place(.span = caller)
                |> expect_value.as_array_list(.span = caller);
            # TODO casting & into &mut
            let list :: &mut ArrayListValue = unsafe_cast(list);
            if &list^ |> ArrayList.length != 0 then (
                let value = list |> ArrayList.pop_back |> claim(.span = caller);
                construct_variant_value(
                    fn_ty^.result,
                    &RcStr.allocate("Some"),
                    :Some (_ => value),
                    .span = caller,
                )
            ) else (construct_variant_value(
                fn_ty^.result,
                &RcStr.allocate("None"),
                :None,
                .span = caller,
            ))
        )
    ));
)
