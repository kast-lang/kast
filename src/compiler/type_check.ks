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
    let fail = (@current TypeCheckContext).fail;
    let { .args = ref actual_args, .result = ref actual_result } = actual^^;
    let { .args = ref expected_args, .result = ref expected_result } = actual^^;
    match Tuple.iter_zip_ensure_same_members(
        &actual_args^^.tuple^.fields,
        &expected_args^^.tuple^.fields,
    ) with (
        | :Ok iter => for { member, actual_arg, expected_arg } in iter do (
            type_check_impl(
                .actual = actual_arg,
                .expected = expected_arg,
            );
        )
        | :Error { .mismatch_unnamed, .mismatch_named } => fail(() => (
            let mut written_smth = false;
            if mismatch_unnamed is :Some { .a, .b } then (
                locked_output.write_str("Expected ");
                locked_output.write_str(&to_string(b) |> as_str);
                locked_output.write_str(" unnamed args, but got ");
                locked_output.write_str(&to_string(a) |> as_str);
                written_smth = true;
            );
            if mismatch_named is :Some {
                .only_a = ref unexpected,
                .only_b = ref expected,
            } then (
                if expected |> ArrayList.length != 0 then (
                    if written_smth then (
                        locked_output.write_str(", ");
                    );
                    locked_output.write_str("missing named arg(s) ");
                    for { i, name } in (
                        expected |> ArrayList.iter |> std.iter.enumerate
                    ) do (
                        if i != 0 then (
                            locked_output.write_str(", ");
                        );
                        locked_output.write(name);
                    );
                    written_smth = true;
                );
                if unexpected |> ArrayList.length != 0 then (
                    if written_smth then (
                        locked_output.write_str(", ");
                    );
                    locked_output.write_str("arg(s) ");
                    for { i, name } in (
                        unexpected |> ArrayList.iter |> std.iter.enumerate
                    ) do (
                        if i != 0 then (
                            locked_output.write_str(", ");
                        );
                        locked_output.write(name);
                    );
                    locked_output.write_str(" were not expected");
                );
            );
        ))
    );
    type_check_impl(.actual = actual_result, .expected = expected_result);
);

const type_check_tuple = (
    .actual :: &TupleTy,
    .expected :: &TupleTy,
) => (
    let fail = (@current TypeCheckContext).fail;
    match Tuple.iter_zip_ensure_same_members(
        &actual^^.fields,
        &expected^^.fields,
    ) with (
        | :Ok iter => for { member, actual_field, expected_field } in iter do (
            type_check_impl(
                .actual = actual_field,
                .expected = expected_field,
            );
        )
        | :Error { .mismatch_unnamed, .mismatch_named } => fail(() => (
            let mut written_smth = false;
            if mismatch_unnamed is :Some { .a, .b } then (
                locked_output.write_str("Expected ");
                locked_output.write_str(&to_string(b) |> as_str);
                locked_output.write_str(" unnamed fields, but got ");
                locked_output.write_str(&to_string(a) |> as_str);
                written_smth = true;
            );
            if mismatch_named is :Some {
                .only_a = ref unexpected,
                .only_b = ref expected,
            } then (
                if expected |> ArrayList.length != 0 then (
                    if written_smth then (
                        locked_output.write_str(", ");
                    );
                    locked_output.write_str("missing fields ");
                    for { i, name } in (
                        expected |> ArrayList.iter |> std.iter.enumerate
                    ) do (
                        if i != 0 then (
                            locked_output.write_str(", ");
                        );
                        locked_output.write(name);
                    );
                    written_smth = true;
                );
                if unexpected |> ArrayList.length != 0 then (
                    if written_smth then (
                        locked_output.write_str(", ");
                    );
                    locked_output.write_str("fields ");
                    for { i, name } in (
                        unexpected |> ArrayList.iter |> std.iter.enumerate
                    ) do (
                        if i != 0 then (
                            locked_output.write_str(", ");
                        );
                        locked_output.write(name);
                    );
                    locked_output.write_str(" were not expected");
                );
            );
        ))
    );
);

const type_check_oneof = (
    .actual :: &OneOfTy,
    .expected :: &OneOfTy,
) => (
    let fail = (@current TypeCheckContext).fail;
    match ord_map_iter_zip_ensure_same_keys(
        &actual^^.variants,
        &expected^^.variants,
    ) with (
        | :Ok iter => for { label, actual_data, expected_data } in iter do (
            let actual_data = actual_data |> Option.as_ref;
            let expected_data = expected_data |> Option.as_ref;
            match ({ actual_data, expected_data } :: { _, _ }) with (
                | { :None, :None } => ()
                | { :None, :Some expected_data } => fail(() => (
                    locked_output.write_str("variant :");
                    locked_output.write(label);
                    locked_output.write_str(" expected to have data of type ");
                    Ty.print(expected_data);
                ))
                | { :Some actual_data, :None } => fail(() => (
                    locked_output.write_str("variant :");
                    locked_output.write(label);
                    locked_output.write_str(" expected to have no data, got ");
                    Ty.print(actual_data);
                ))
                | { :Some actual_data, :Some expected_data } => (
                    type_check_impl(
                        .actual = actual_data,
                        .expected = expected_data,
                    );
                )
            );
        )
        | :Error { .only_a = ref unexpected, .only_b = ref expected } => fail(() => (
            let mut written_smth = false;
            if expected |> ArrayList.length != 0 then (
                locked_output.write_str("missing variants ");
                for { i, &name } in (
                    expected |> ArrayList.iter |> std.iter.enumerate
                ) do (
                    if i != 0 then (
                        locked_output.write_str(", ");
                    );
                    locked_output.write_str(":");
                    locked_output.write(name);
                );
                written_smth = true;
            );
            if unexpected |> ArrayList.length != 0 then (
                if written_smth then (
                    locked_output.write_str(", ");
                );
                locked_output.write_str("variants ");
                for { i, &name } in (
                    unexpected |> ArrayList.iter |> std.iter.enumerate
                ) do (
                    if i != 0 then (
                        locked_output.write_str(", ");
                    );
                    locked_output.write_str(":");
                    locked_output.write(name);
                );
                locked_output.write_str(" were not expected");
            );
        ))
    );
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
            | { &(:OneOf ref a), &(:OneOf ref b) } => type_check_oneof(
                .actual = a,
                .expected = b,
            )
            | { &(:OneOf _), _ } => fail()
            | { _, &(:OneOf _) } => fail()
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
