use (import "./_common.ks").*;

() => (
    init_fn("sys.chdir", @move (fn_ty, .span) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let dir = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            @native "Kast_chdir(\(&dir |> RcStr.as_str))";
            Value.UNIT
        )
    ));
    init_fn("sys.exec", @move (fn_ty, .span) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let cmd = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            let exit_code :: IntValue = @native ''
                Kast_exec(\(&cmd |> RcStr.as_str))'';
            Value.new_inferred(
                :Int exit_code,
                fn_ty^.result,
            )
        )
    ));
    init_fn("sys.exec_and_capture_output", @move (fn_ty, .span) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let cmd = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            let result :: @opaque_type "Kast_ExecResult" = @native ''
                Kast_exec_and_capture_output(\(&cmd |> RcStr.as_str))'';
            let exit_code = @native "\(result).exit_code";
            let stdout = RcStr.from_String(@native "\(result).sout");
            let stderr = RcStr.from_String(@native "\(result).serr");
            let mut fields = Tuple.new();
            &mut fields |> Tuple.add_named(
                RcStr.allocate("exit_code"),
                ty => Value.new_inferred(:Int exit_code, ty)
            );
            &mut fields |> Tuple.add_named(
                RcStr.allocate("stdout"),
                ty => Value.new_inferred(:String stdout, ty)
            );
            &mut fields |> Tuple.add_named(
                RcStr.allocate("stderr"),
                ty => Value.new_inferred(:String stderr, ty)
            );
            construct_tuple_value(
                .span = caller,
                fn_ty^.result,
                fields,
            )
        )
    ));
    init_fn("sys.argv", @move (fn_ty, .span) => (
        let element_ty = fn_ty^.result
            |> expect_ty.into_array_list_element(.span);
        @move (args :: Args, .caller :: Span) -> Value => (
            let mut argv = ArrayList.new();
            for &arg in (
                &(@current Interpreter.StateContext)^.argv
                    |> ArrayList.iter
            ) do (
                let arg :: Value = Value.new_inferred(
                    :String arg,
                    element_ty,
                );
                &mut argv |> ArrayList.push_back(Place.init(arg));
            );
            Value.new_inferred(
                :ArrayList argv,
                fn_ty^.result,
            )
        )
    ));
    init_fn("sys.env", @move (fn_ty, .span) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let name = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            if std.sys.get_env(&name |> RcStr.as_str) is :Some value then (
                construct_variant_value(
                    fn_ty^.result,
                    &RcStr.allocate("Some"),
                    :Some (ty => Value.new_inferred(
                        :String RcStr.from_String(value),
                        ty
                    )),
                    .span = caller,
                )
            ) else (
                construct_variant_value(
                    fn_ty^.result,
                    &RcStr.allocate("None"),
                    :None,
                    .span = caller,
                )
            )
        )
    ));
)
