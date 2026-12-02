use (import "./_common.ks").*;

() => (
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
)
