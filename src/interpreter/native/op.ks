use (import "./_common.ks").*;

const init_op = (name :: &str, f :: (Type, std.Ast, std.Ast) -> std.Ast) => (
    let a = `(a);
    let b = `(b);
    `(
        init_fn(name, @move (fn_ty, .span) => (
            @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
                if &args |> ArrayList.length != 2 then (
                    panic("Expected 2 args");
                );
                let shape :: ValueShape = match (&fn_ty^.args.[0]
                    |> Ty.ensure_inferred_or(() => (
                        panic("type not inferred")
                    )))^ with (
                    | :Int _ => (
                        let $a = args.[0] |> expect_value.with_span.into_int;
                        let $b = args.[1] |> expect_value.with_span.into_int;
                        :Int $(f(Int64, a, b))
                    )
                    | :Float _ => (
                        let $a = args.[0] |> expect_value.with_span.into_float;
                        let $b = args.[1] |> expect_value.with_span.into_float;
                        :Float $(f(Float64, a, b))
                    )
                );
                Value.new_inferred(shape, fn_ty^.result)
            )
        ));
    )
);

() => (
    include_ast init_op("+", (ty, a, b) => `($a + $b));
    include_ast init_op("-", (ty, a, b) => `($a - $b));
    include_ast init_op("*", (ty, a, b) => `($a * $b));
    include_ast init_op("/", (ty, a, b) => `($a / $b));
    include_ast init_op("%", (ty, a, b) => (
        if std.reflection.type_info(ty) is :Float64 then (
            `(
                @native "#include <math.h>";
                @native "fmod(\($a), \($b))"
            )
        ) else (
            `($a % $b)
        )
    ));
)
