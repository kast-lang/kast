module:

use (import "../_common.ks").*;

const InitContext = @context type (&mut Native.Map);

const init_value = (
    name :: &str,
    value :: Value,
) => (
    (@current InitContext) |> OrdMap.add(RcStr.allocate(name), { .get = @move (...) => value });
);

const init_value_with = (
    name :: &str,
    value :: (Ty, .span :: Span) -> Value,
) => (
    (@current InitContext) |> OrdMap.add(RcStr.allocate(name), { .get = value });
);

const init_fn = (
    name :: &str,
    f :: (FnTy, .span :: Span) -> NativeFnImpl,
) => (
    let name = RcStr.allocate(name);
    init_value_with(&name |> RcStr.as_str, @move (ty, .span) => (
        let ty_error = @move (msg :: () -> ()) -> Never => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = @move () => (
                    locked_output.write_str("Native ");
                    locked_output.write_escaped(&name);
                    msg();
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        let ty_shape = &ty |> Ty.ensure_inferred_or(() => (
            ty_error(() => locked_output.write_str(" type was not inferred"))
                |> from_never
        ));
        let fn_ty = match ty_shape^ with (
            | :Fn fn_ty => fn_ty
            | _ => ty_error(() => (
                locked_output.write_str(" is supposed to be a function");
                locked_output.write_str(", but type is ");
                Ty.print(&ty);
            )) |> from_never
        );
        Value.new_inferred(
            :NativeFn {
                .name = :Some name,
                .@"impl" = f(fn_ty, .span),
            },
            ty,
        )
    ));
);

const init_ty = (name :: &str, ty :: Ty) => (
    init_value(
        &format!("type \(name)") |> as_str,
        Value.new_inferred(:Type ty, Ty.TYPE),
    );
);

const init_generic_ty = (name :: &str, ty :: Ty -> Ty) => (
    init_fn(
        &format!("type \(name)") |> as_str,
        @move (fn_ty, .span) => (
            @move (args :: Args, .caller :: Span) -> Value => (
                let arg = args^.tuple
                    |> Tuple.unwrap_unnamed_1
                    |> expect_value.into_type(.span = caller);
                Value.new_inferred(:Type ty(arg), Ty.TYPE)
            )
        ),
    );
);

const construct_native_fn_value = (
    .span :: Span,
    .name :: Option.t[RcStr],
    ty :: Ty,
    @"impl" :: &FnTy -> NativeFnImpl,
) -> Value => (
    let fn_ty = ty |> expect_ty.into_fn(.span);
    Value.new_inferred(
        :NativeFn {
            .name,
            .@"impl" = @"impl"(&fn_ty),
        },
        ty,
    )
);

const construct_variant_value = (
    .span :: Span,
    ty :: Ty,
    label :: &RcStr,
    data :: Option.t[type (Ty -> Value)],
) -> Value => (
    let oneof_ty = ty |> expect_ty.into_oneof(.span);
    match (
        &oneof_ty^.variants
            |> OrdMap.get(label)
            |> Option.unwrap
            |> Option.as_ref
    ) with (
        | :Some data_ty => (
            let data = Place.init((data |> Option.unwrap)(data_ty^));
            Value.new_inferred(
                :Variant { .label = label^, .data = :Some data },
                ty,
            )
        )
        | :None => Value.new_inferred(
            :Variant { .label = label^, .data = :None },
            ty,
        )
    )
);

const construct_tuple_value = (
    .span :: Span,
    ty :: Ty,
    construct_fields :: Tuple.t[type (Ty -> Value)],
) -> Value => (
    let tuple_ty = ty |> expect_ty.into_tuple(.span);
    let mut fields = Tuple.new();
    for { member, construct_field } in construct_fields |> Tuple.into_iter do (
        let field_value :: Value = construct_field(
            (&tuple_ty^.fields |> Tuple.get(member))^
        );
        let field_place = Place.init(field_value);
        &mut fields |> Tuple.add(Tuple.Member.name(member), field_place);
    );
    Value.new_inferred(
        :Tuple {
            .fields,
        },
        ty,
    )
);
