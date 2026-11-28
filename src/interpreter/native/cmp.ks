use (import "./_common.ks").*;

const init_cmp_op = (name :: &str, f :: (std.Ast, std.Ast) -> std.Ast) -> std.Ast => (
    let a = `(a);
    let b = `(b);
    `(
        init_fn(name, @move (fn_ty, .span) => (
            @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
                if &args |> ArrayList.length != 2 then (
                    panic("Expected 2 args");
                );
                let result = match (&fn_ty^.args.[0]
                    |> Ty.ensure_inferred_or(() => (
                        panic("type not inferred")
                    )))^ with (
                    | :Int _ => (
                        let $a = args.[0] |> expect_value.with_span.into_int;
                        let $b = args.[1] |> expect_value.with_span.into_int;
                        $(f(a, b))
                    )
                    | :Float _ => (
                        let $a = args.[0] |> expect_value.with_span.into_float;
                        let $b = args.[1] |> expect_value.with_span.into_float;
                        $(f(a, b))
                    )
                );
                Rc.new({ .shape = :Bool result, .ty = Ty.BOOL })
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
