use (import "./_common.ks").*;

module:

const TypeCheckContext = @context newtype {
    .fail :: (() -> ()) -> (),
};

const type_check = (
    .actual :: Ty,
    .expected :: Ty,
    .span :: Span,
) => (
    with TypeCheckContext = {
        .fail = (message) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span,
                .message,
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    };
    type_check_impl(.actual = &actual, .expected = &expected)
);

const type_check_fn = (
    .actual :: &FnTy,
    .expected :: &FnTy,
) => (
    let fail = () => (@current TypeCheckContext).fail(() => (
        locked_output.write_str("TODO type check fn");
    ));
    fail();
);

const type_check_tuple = (
    .actual :: &TupleTy,
    .expected :: &TupleTy,
) => (
    let fail = () => (@current TypeCheckContext).fail(() => (
        locked_output.write_str("TODO type check tuple");
    ));
    fail();
);

const type_check_impl = (
    .actual :: &Ty,
    .expected :: &Ty,
) => (
    let fail = () => (@current TypeCheckContext).fail(() => (
        locked_output.write_str("Expected ");
        Ty.print(expected);
        locked_output.write_str(", got ");
        Ty.print(actual);
    ));
    # TODO not unite, but substyping
    let unite_shape = (actual, expected) => (
        match ({ &actual, &expected } :: { _, _ }) with (
            | { &(:Unit), &(:Unit) } => ()
            | { &(:Unit), _ } => fail()
            | { _, &(:Unit) } => fail()
            | { &(:Bool), &(:Bool) } => ()
            | { &(:Bool), _ } => fail()
            | { _, &(:Bool) } => fail()
            | {
                &(:Int { .signed = signed_a, .bits = bits_a }),
                &(:Int { .signed = signed_b, .bits = bits_b }),
            } => (
                if signed_a != signed_b then fail();
                match { bits_a, bits_b } with (
                    | { :Some a, :Some b } => (
                        if a != b then fail();
                    )
                    | { :None, :None } => ()
                    | { :Some _, :None } => fail()
                    | { :None, :Some _ } => fail()
                );
            )
            | { &(:Int _), _ } => fail()
            | { _, &(:Int _) } => fail()
            | {
                &(:Float { .bits = bits_a }),
                &(:Float { .bits = bits_b }),
            } => (
                match { bits_a, bits_b } with (
                    | { :Some a, :Some b } => (
                        if a != b then fail();
                    )
                    | { :None, :None } => ()
                    | { :Some _, :None } => fail()
                    | { :None, :Some _ } => fail()
                );
            )
            | { &(:Float _), _ } => fail()
            | { _, &(:Float _) } => fail()
            | { &(:Char), &(:Char) } => ()
            | { &(:Char), _ } => fail()
            | { _, &(:Char) } => fail()
            | { &(:String), &(:String) } => ()
            | { &(:String), _ } => fail()
            | { _, &(:String) } => fail()
            | { &(:StringSlice), &(:StringSlice) } => ()
            | { &(:StringSlice), _ } => fail()
            | { _, &(:StringSlice) } => fail()
            | { &(:Ast), &(:Ast) } => ()
            | { &(:Ast), _ } => fail()
            | { _, &(:Ast) } => fail()
            | { &(:Fn ref a), &(:Fn ref b) } => type_check_fn(
                .actual = a,
                .expected = b,
            )
            | { &(:Fn _), _ } => fail()
            | { _, &(:Fn _) } => fail()
            | { &(:Tuple ref a), &(:Tuple ref b) } => type_check_tuple(
                .actual = a,
                .expected = b,
            )
            | { &(:Tuple _), _ } => fail()
            | { _, &(:Tuple _) } => fail()
            | { &(:Ref ref a), &(:Ref ref b) } => (
                if a^.mutable != b^.mutable then (
                    fail();
                );
                type_check_impl(
                    .actual = &a^.referenced,
                    .expected = &b^.referenced,
                );
            )
            | { &(:Ref _), _ } => fail()
            | { _, &(:Ref _) } => fail()
            | { &(:ArrayList ref a), &(:ArrayList ref b) } => type_check_impl(
                .actual = a,
                .expected = b,
            )
            | { &(:ArrayList _), _ } => fail()
            | { _, &(:ArrayList _) } => fail()
            | { &(:UnwindToken ref a), &(:UnwindToken ref b) } => type_check_impl(
                .actual = a,
                .expected = b,
            )
            | { &(:UnwindToken _), _ } => fail()
            | { _, &(:UnwindToken _) } => fail()
            | { &(:Type), &(:Type) } => ()
            | { &(:Type), _ } => fail()
            | { _, &(:Type) } => fail()
        );
        actual
    );
    Inference.Var.unite(actual^, expected^, unite_shape);
);

const check_expected = (
    actual :: Ty,
    .expected_ty :: Option.t[Ty],
    .span :: Span,
) -> Ty => (
    if expected_ty is :Some expected then (
        type_check(.actual, .expected, .span);
    );
    actual
);

const unreachable_ty = (
    .expected_ty :: Option.t[Ty],
) -> Ty => (
    expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred)
);
