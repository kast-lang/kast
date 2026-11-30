use (import "./_common.ks").*;

const init_op = (name :: &str, f :: (Type, std.Ast, std.Ast) -> std.Ast) => (
    let a = `(a);
    let b = `(b);
    `(
        init_fn(name, @move (fn_ty, .span) => (
            @move (args :: Args, .caller :: Span) -> Value => (
                let { $a, $b } = args^.tuple |> Tuple.unwrap_unnamed_2;
                let shape :: ValueShape = match (&fn_ty^.args^.tuple^.fields
                    |> Tuple.get_unnamed(0)
                    |> Ty.ensure_inferred_or(() => (
                        panic("type not inferred")
                    )))^ with (
                    | :Int _ => (
                        let $a = $a |> expect_value.into_int(.span = caller);
                        let $b = $b |> expect_value.into_int(.span = caller);
                        :Int $(f(Int64, a, b))
                    )
                    | :Float _ => (
                        let $a = $a |> expect_value.into_float(.span = caller);
                        let $b = $b |> expect_value.into_float(.span = caller);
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
