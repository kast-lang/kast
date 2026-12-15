use (import "./_common.ks").*;

const init_unary_op = (
    name :: &str,
    f :: (Type, std.Ast, .caller :: std.Ast) -> std.Ast,
) => (
    let a = `(a);
    let caller = `(caller);
    `(
        init_fn(name, @move (fn_ty, .span) => (
            @move (args :: Args, .$caller :: Span) -> Value => (
                let $a = args^.tuple |> Tuple.unwrap_unnamed_1;
                let shape :: ValueShape = match (&fn_ty^.args^.tuple^.fields
                    |> Tuple.get_unnamed(0)
                    |> Ty.ensure_inferred_or(() => (
                        panic("type not inferred")
                    )))^ with (
                    | :Int _ => (
                        let $a = $a |> expect_value.into_int(.span = $caller);
                        :Int $(f(Int64, a, .caller))
                    )
                    | :Float _ => (
                        let $a = $a |> expect_value.into_float(.span = $caller);
                        :Float $(f(Float64, a, .caller))
                    )
                );
                Value.new_inferred(shape, fn_ty^.result)
            )
        ));
    )
);

const init_op = (
    name :: &str,
    f :: (Type, std.Ast, std.Ast, .caller :: std.Ast) -> std.Ast,
) => (
    let a = `(a);
    let b = `(b);
    let caller = `(caller);
    `(
        init_fn(name, @move (fn_ty, .span) => (
            @move (args :: Args, .$caller :: Span) -> Value => (
                let { $a, $b } = args^.tuple |> Tuple.unwrap_unnamed_2;
                let shape :: ValueShape = match (&fn_ty^.args^.tuple^.fields
                    |> Tuple.get_unnamed(0)
                    |> Ty.ensure_inferred_or(() => (
                        panic("type not inferred")
                    )))^ with (
                    | :Int _ => (
                        let $a = $a |> expect_value.into_int(.span = $caller);
                        let $b = $b |> expect_value.into_int(.span = $caller);
                        :Int $(f(Int64, a, b, .caller))
                    )
                    | :Float _ => (
                        let $a = $a |> expect_value.into_float(.span = $caller);
                        let $b = $b |> expect_value.into_float(.span = $caller);
                        :Float $(f(Float64, a, b, .caller))
                    )
                );
                Value.new_inferred(shape, fn_ty^.result)
            )
        ));
    )
);

const init_int_only_op = (
    name :: &str,
    f :: (Type, std.Ast, std.Ast, .caller :: std.Ast) -> std.Ast,
) => (
    init_op(name, (ty, a, b, .caller) => (
        if std.reflection.type_info(ty) is :Float64 then (
            `(Diagnostic.report_and_unwind_fmt!(
                :Error,
                :Interpreter,
                "\(name) doesn't work on \(ty)",
                .span = $caller,
            ))
        ) else f(ty, a, b, .caller)
    ))
);

const init_int_only_unary_op = (
    name :: &str,
    f :: (Type, std.Ast, .caller :: std.Ast) -> std.Ast,
) => (
    init_unary_op(name, (ty, a, .caller) => (
        if std.reflection.type_info(ty) is :Float64 then (
            `(Diagnostic.report_and_unwind_fmt!(
                :Error,
                :Interpreter,
                "\(name) doesn't work on \(ty)",
                .span = $caller,
            ))
        ) else f(ty, a, .caller)
    ))
);

() => (
    include_ast init_op(
        "+",
        (ty, a, b, .caller = _) => `($a + $b),
    );
    include_ast init_op(
        "-",
        (ty, a, b, .caller = _) => `($a - $b),
    );
    include_ast init_op(
        "*",
        (ty, a, b, .caller = _) => `($a * $b),
    );
    include_ast init_op(
        "/",
        (ty, a, b, .caller = _) => `($a / $b),
    );
    include_ast init_op(
        "%",
        (ty, a, b, .caller = _) => (
            if std.reflection.type_info(ty) is :Float64 then (
                `(
                    @native "#include <math.h>";
                    @native "fmod(\($a), \($b))"
                )
            ) else (
                `($a % $b)
            )
        ),
    );
    include_ast init_int_only_op(
        "bit_and",
        (ty, a, b, .caller = _) => `(std.op.bit_and($a, $b)),
    );
    include_ast init_int_only_op(
        "bit_not",
        (ty, a, b, .caller = _) => `(std.op.bit_or($a, $b)),
    );
    include_ast init_int_only_op(
        "bit_or",
        (ty, a, b, .caller = _) => `(std.op.bit_or($a, $b)),
    );
    include_ast init_int_only_unary_op(
        "bit_not",
        (ty, a, .caller = _) => `(std.op.bit_not($a)),
    );
    include_ast init_int_only_op(
        "bit_xor",
        (ty, a, b, .caller = _) => `(std.op.bit_xor($a, $b)),
    );
    include_ast init_int_only_op(
        "bit_shift_left",
        (ty, a, b, .caller = _) => `(std.op.bit_shift_left($a, $b)),
    );
    include_ast init_int_only_op(
        "bit_shift_right",
        (ty, a, b, .caller = _) => `(std.op.bit_shift_right($a, $b)),
    );
)
