module:

use (import "../_common.ks").*;

const InitContext = @context type (&mut Native.Map);

const NativeFnImpl = type (
    (ArrayList.t[ValueWithSpan], .caller :: Span) -> Value
);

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
    init_value_with(name, @move (ty, .span) => (
        let ty_error = @move (msg :: () -> ()) -> Never => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = @move () => (
                    locked_output.write_str("Native ");
                    locked_output.write_escaped(&RcStr.allocate(name));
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
        Rc.new({
            .shape = :NativeFn {
                .name = :Some RcStr.allocate(name),
                .@"impl" = f(fn_ty, .span),
            },
            .ty,
        })
    ));
);

const init_ty = (name :: &str, ty :: Ty) => (
    init_value(
        &format!("type \(name)") |> as_str,
        Rc.new({ .shape = :Type ty, .ty = Ty.TYPE }),
    );
);
