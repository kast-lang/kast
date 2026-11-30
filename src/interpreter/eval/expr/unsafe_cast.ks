use (import "../_common.ks").*;

const unable = (name :: &str, .span :: Span) -> Never => (
    let diagnostic = {
        .severity = :Error,
        .source = :Interpreter,
        .span,
        .message = () => (
            locked_output.write_str("unable to use ");
            locked_output.write_str(name);
            locked_output.write_str(" in ffi");
        ),
        .related = ArrayList.new(),
    };
    Diagnostic.report_and_unwind(diagnostic)
);
const not_inferred = (.span :: Span) -> Never => (
    let diagnostic = {
        .severity = :Error,
        .source = :Interpreter,
        .span,
        .message = () => (
            locked_output.write_str("couldn't infer cast target type");
        ),
        .related = ArrayList.new(),
    };
    Diagnostic.report_and_unwind(diagnostic)
);

const @"impl" = (
    module:

    const convert_type_for_ffi = (ty :: &Ty, .is_return :: Bool, .span :: Span) -> ffi.Type => (
        let unable = (...args) => unable(...args) |> from_never;
        let ty = ty |> Ty.ensure_inferred_or(() => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    locked_output.write_str("couldn't infer cast target type");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ));
        match ty^ with (
            | :Unit => (
                if is_return then (
                    @native "ffi_type_void"
                ) else (
                    unable("unit as arg", .span)
                )
            )
            | :Bool => @native "ffi_type_uchar"
            | :Int { .signed, .bits } => with_return (
                let bits = bits |> Option.unwrap_or(32);
                if signed then (
                    if bits == 8 then (
                        return @native "ffi_type_sint8";
                    );
                    if bits == 16 then (
                        return @native "ffi_type_sint16";
                    );
                    if bits == 32 then (
                        return @native "ffi_type_sint32";
                    );
                    if bits == 64 then (
                        return @native "ffi_type_sint64";
                    );
                    unable("bit width", .span)
                ) else (
                    if bits == 8 then (
                        return @native "ffi_type_uint8";
                    );
                    if bits == 16 then (
                        return @native "ffi_type_uint16";
                    );
                    if bits == 32 then (
                        return @native "ffi_type_uint32";
                    );
                    if bits == 64 then (
                        return @native "ffi_type_uint64";
                    );
                    unable("bit width", .span)
                )
            )
            | :Float { .bits } => with_return (
                let bits = bits |> Option.unwrap_or(64);
                if bits == 32 then (
                    return @native "ffi_type_float";
                );
                if bits == 64 then (
                    return @native "ffi_type_double";
                );
                if bits == 80 then (
                    # TODO longdouble can be 128 bits
                    return @native "ffi_type_longdouble";
                );
                unable("bit width", .span)
            )
            | :String => @native "ffi_type_pointer"
            | :Type => unable("type", .span)
            | :Fn _ => unable("fn", .span)
            | :Tuple ref tuple_ty => (
                let { .fields = ref fields } = tuple_ty^^;
                # TODO leaks
                let mut elements = ArrayList.new();
                for { _member, field_ty } in fields |> Tuple.iter do (
                    let element = convert_type_for_ffi(field_ty, .is_return = false, .span);
                    &mut elements |> ArrayList.push_back(Box.leak(Box.new(element)));
                );
                &mut elements |> ArrayList.push_back(@native "NULL");
                @native ''
                    (ffi_type) {
                        .size = 0,
                        .alignment = 0,
                        .type = FFI_TYPE_STRUCT,
                        .elements = \(elements).buf,
                    }''
            )
            | :UnwindToken _ => unable("unwind token", .span)
            | :Ast => unable("ast", .span)
            | :Opaque _ => unable("opaque", .span)
        )
    );

    const convert_value_for_ffi = (
        value :: &Value,
        ty :: &ffi.Type,
        .span :: Span,
    ) -> std.target.c.void_ptr => with_return (
        let unable = (...args) => unable(...args) |> from_never;
        let value_shape = value |> Value.ensure_inferred_or(() => (
            return unable("not inferred value", .span)
        ));
        match value_shape^ with (
            | :Unit => unable("unit as arg", .span)
            | :Bool ref value => @native "\(value)"
            | :Int ref value => (
                @native "\(value)"
            )
            | :Float ref value => (
                # TODO bit width
                @native "\(value)"
            )
            | :String ref s => (
                # TODO leaks?
                let c_string = std.target.c.C_String.from_str(s |> RcStr.as_str);
                @native "\(Box.leak(Box.new(c_string)))"
            )
            | :Type _ => unable("type", .span)
            | :Fn _ => unable("fn", .span)
            | :Tuple { .fields = ref fields } => (
                # TODO leak
                let result = @native "Kast_allocate_raw(\(ty)->size)";
                const size_t = @opaque_type "size_t";
                let offsets :: @opaque_type "size_t*" = @native ''
                    Kast_allocate_array(\(size_t), \(fields |> Tuple.length))'';
                @defer @native "Kast_free(\(offsets))";
                @native "ffi_get_struct_offsets(FFI_DEFAULT_ABI, \(ty), \(offsets))";
                for { i, { _member, field } } in fields |> Tuple.iter |> std.iter.enumerate do (
                    let field_ty = @native "\(ty)->elements[\(i)]";
                    let field = convert_value_for_ffi(read_place(field, .span), field_ty, .span);
                    @native "memcpy((char*)\(result) + \(offsets)[\(i)], \(field), \(field_ty)->size)";
                );
                result
            )
            | :UnwindToken _ => unable("unwind token", .span)
            | :Ast _ => unable("ast", .span)
            | :NativeOpaque _ => unable("native opaque", .span)
        )
    );

    const unsafe_cast = (value :: Value, ty :: Ty, .span :: Span) -> Value => (
        let fail = () -> Never => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    Value.print(&value);
                    locked_output.write_str(" can not be casted into ");
                    Ty.print(&ty);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        let value_shape = &value |> Value.ensure_inferred_or(() => fail() |> from_never);
        match value_shape^ with (
            | :NativeOpaque opaque => (
                let ty_shape = &ty |> Ty.ensure_inferred_or(() => not_inferred(.span));
                match ty_shape^ with (
                    | :Fn fn_ty => (
                        let {
                            .args = ref arg_types,
                            .result = ref result_ty,
                        } = fn_ty^;
                        let arg_types = (
                            if &arg_types^^.tuple^.fields |> Tuple.named_length != 0 then (
                                fail();
                            );
                            &arg_types^^.tuple^.fields.unnamed
                        );
                        let fn_ptr = @native "(void*)\(opaque)";
                        let ffi_result = convert_type_for_ffi(result_ty, .is_return = true, .span);
                        let mut ffi_args = ArrayList.new();
                        for arg in arg_types |> ArrayList.iter do (
                            &mut ffi_args |> ArrayList.push_back(
                                convert_type_for_ffi(arg, .is_return = false, .span)
                            );
                        );
                        let cif = ffi.prep_cif(
                            @native "FFI_DEFAULT_ABI",
                            ffi_result,
                            ffi_args,
                        );
                        let result_ty = result_ty^;
                        let @"impl" = @move (
                            args :: Args,
                            .caller :: Span,
                        ) -> Value => (
                            if &args^.tuple |> Tuple.named_length != 0 then (
                                panic("no named args in ffi pls thx");
                            );
                            let mut ffi_args = ArrayList.new();
                            for { i, arg } in (
                                &args^.tuple.unnamed |> ArrayList.iter |> std.iter.enumerate
                            ) do (
                                let arg_ptr = convert_value_for_ffi(arg, &cif.args.[i], .span = caller);
                                &mut ffi_args |> ArrayList.push_back(arg_ptr);
                            );
                            let call = result_ptr => (
                                ffi.call(&cif, fn_ptr, result_ptr, &ffi_args |> ArrayList.as_slice);
                            );
                            let result_ty_shape = &result_ty
                                |> Ty.ensure_inferred_or(() => panic("unreachable"));
                            let unable = s => unable(s, .span) |> from_never;
                            let result_shape :: ValueShape = match result_ty_shape^ with (
                                | :Unit => (
                                    call(@native "NULL");
                                    :Unit
                                )
                                | :Bool => (
                                    let mut value = @native "#uninitialized";
                                    call(@native "\(&mut value)");
                                    :Bool value
                                )
                                | :Int { .signed, .bits } => (
                                    let bits = bits |> Option.unwrap_or(32);
                                    let mut value = 0;
                                    call(@native "\(&mut value)");
                                    if signed then (
                                        let shift = 64 - bits;
                                        value = @native "\(value) << \(shift) >> \(shift)";
                                    );
                                    :Int value
                                )
                                | :Float _ => (
                                    let mut result = 0;
                                    call(@native "\(&mut result)");
                                    :Float result
                                )
                                | :String => (
                                    let mut c_string = @native "#uninitialized";
                                    call(@native "\(&mut c_string)");
                                    :String RcStr.from_String(std.target.c.C_str.to_String(c_string))
                                )
                                | :Type => unable("type")
                                | :Fn _ => unable("fn")
                                | :Tuple _ => unable("tuple")
                                | :UnwindToken _ => unable("unwind token")
                                | :Ast => unable("ast")
                                | :Opaque _ => unable("opaque")
                            );
                            Value.new_inferred(
                                result_shape,
                                result_ty,
                            )
                        );
                        Value.new_inferred(
                            :NativeFn {
                                .name = :None,
                                .@"impl",
                            },
                            ty,
                        )
                    )
                    | _ => fail() |> from_never
                )
            )
            | _ => fail() |> from_never
        )
    );
);

(.expr, value) => (
    let value = eval(value);
    @"impl".unsafe_cast(value, expr^^.ty, .span = expr^^.span)
)
