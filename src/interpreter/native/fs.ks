use (import "./_common.ks").*;

() => (
    init_fn("fs.read_file", @move (fn_ty, .span = _) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let path = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            let file_contents = std.fs.read_file(&path |> RcStr.as_str);
            Value.new_inferred(
                :String RcStr.from_String(file_contents),
                fn_ty^.result,
            )
        )
    ));
)
