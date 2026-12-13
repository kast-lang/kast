use (import "./_common.ks").*;

const init_cmp_op = (name :: &str, f :: (std.Ast, std.Ast) -> std.Ast) -> std.Ast => (
    let a = `(a);
    let b = `(b);
    `(
        init_fn(name, @move (fn_ty, .span) => (
            @move (args :: Args, .caller :: Span) -> Value => (
                let { $a, $b } = args^.tuple |> Tuple.unwrap_unnamed_2;
                let result = match (&fn_ty^.args^.tuple^.fields
                    |> Tuple.get_unnamed(0)
                    |> Ty.ensure_inferred_or(() => (
                        panic("type not inferred")
                    )))^ with (
                    | :Bool => (
                        let $a = $a |> expect_value.into_bool(.span = caller);
                        let $b = $b |> expect_value.into_bool(.span = caller);
                        $(f(a, b))
                    )
                    | :Int _ => (
                        let $a = $a |> expect_value.into_int(.span = caller);
                        let $b = $b |> expect_value.into_int(.span = caller);
                        $(f(a, b))
                    )
                    | :String => (
                        let $a = $a |> expect_value.into_string(.span = caller);
                        let $b = $b |> expect_value.into_string(.span = caller);
                        $(f(a, b))
                    )
                    | :StringSlice => (
                        let $a = $a |> expect_value.into_string(.span = caller);
                        let $b = $b |> expect_value.into_string(.span = caller);
                        $(f(a, b))
                    )
                    | :Char => (
                        let $a = $a |> expect_value.into_char(.span = caller);
                        let $b = $b |> expect_value.into_char(.span = caller);
                        $(f(a, b))
                    )
                    | :Float _ => (
                        let $a = $a |> expect_value.into_float(.span = caller);
                        let $b = $b |> expect_value.into_float(.span = caller);
                        $(f(a, b))
                    )
                );
                Value.new_inferred(:Bool result, Ty.BOOL)
            )
        ))
    )
);

() => (
    include_ast init_cmp_op("<", (a, b) => `($a < $b));
    include_ast init_cmp_op("<=", (a, b) => `($a <= $b));
    include_ast init_cmp_op("==", (a, b) => `($a == $b));
    include_ast init_cmp_op("!=", (a, b) => `($a != $b));
    include_ast init_cmp_op(">=", (a, b) => `($a >= $b));
    include_ast init_cmp_op(">", (a, b) => `($a > $b));
)
