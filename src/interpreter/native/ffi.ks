use (import "./_common.ks").*;

const init_dlopen = () => (
    let name = "ffi.dlopen";
    let @"impl" = @move (expected_ty, .span) => (
        let fn_ty = &expected_ty |> Ty.ensure_inferred_or(() => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    locked_output.write_str("Type needs to be inferred for ");
                    locked_output.write_str(name);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ));
        let fn_ty = match fn_ty^ with (
            | :Fn ty => ty
            | _ => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str(name);
                        locked_output.write_str(" needs to be a fn, not ");
                        Ty.print(&expected_ty);
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
        );
        let @"impl" = @move (args :: Args, .caller :: Span) -> Value => (
            let path = args^.tuple
                |> Tuple.unwrap_unnamed_1
                |> expect_value.into_string(.span = caller);
            let path_c = std.target.c.C_String.from_str(&path |> RcStr.as_str);
            @defer std.target.c.C_String.drop(path_c);
            let lib :: std.target.c.void_ptr = @native "dlopen(\(@unsafe_copy path_c), RTLD_NOW)";
            if @native "\(lib) == NULL" then (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span = caller,
                    .message = () => (
                        locked_output.write_str("Failed to dlopen ");
                        locked_output.write_escaped(&path);
                        locked_output.write_str(": ");
                        locked_output.write_str(
                            std.target.c.C_str.to_str(@native "dlerror()")
                        );
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            );
            Value.new_inferred(
                :NativeOpaque (@native "(size_t)\(lib)"),
                fn_ty^.result,
            )
        );
        Value.new_inferred(
            :NativeFn {
                .name = :Some RcStr.allocate(name),
                .@"impl",
            },
            expected_ty,
        )
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.INT);
            &mut args |> ArrayList.push_back(Ty.INT);
            ArgTypes.new(Tuple.from_array_list(args))
        ),
        .result = Ty.INT,
    }));
    init_value_with(name, @"impl");
);

const init_dlsym = () => (
    let name = "ffi.dlsym";
    let @"impl" = @move (expected_ty, .span) => (
        let fn_ty = &expected_ty |> Ty.ensure_inferred_or(() => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    locked_output.write_str("Type needs to be inferred for ");
                    locked_output.write_str(name);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ));
        let fn_ty = match fn_ty^ with (
            | :Fn ty => ty
            | _ => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str(name);
                        locked_output.write_str(" needs to be a fn, not ");
                        Ty.print(&expected_ty);
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
        );
        let @"impl" = @move (args :: Args, .caller :: Span) -> Value => (
            let { lib, name } = args^.tuple |> Tuple.unwrap_unnamed_2;
            let lib :: std.target.c.void_ptr = (
                let lib = lib |> expect_value.into_native_opaque(.span = caller);
                @native "(void*)\(lib)"
            );
            let name = name |> expect_value.into_string(.span = caller);
            let name_c = std.target.c.C_String.from_str(&name |> RcStr.as_str);
            @defer std.target.c.C_String.drop(name_c);
            let result :: std.target.c.void_ptr = @native "dlsym(\(lib), \(@unsafe_copy name_c))";
            let error = @native "dlerror()";
            if @native "\(error) != NULL" then (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span = caller,
                    .message = () => (
                        locked_output.write_str("Failed to dlsym ");
                        locked_output.write_escaped(&name);
                        locked_output.write_str(": ");
                        locked_output.write_str(
                            std.target.c.C_str.to_str(error)
                        );
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            );
            Value.new_inferred(
                :NativeOpaque (@native "(size_t)\(result)"),
                fn_ty^.result,
            )
        );
        Value.new_inferred(
            :NativeFn {
                .name = :Some RcStr.allocate(name),
                .@"impl",
            },
            expected_ty,
        )
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.INT);
            &mut args |> ArrayList.push_back(Ty.INT);
            ArgTypes.new(Tuple.from_array_list(args))
        ),
        .result = Ty.INT,
    }));
    init_value_with(name, @"impl");
);

() => (
    @native "#include <dlfcn.h>";
    @native "#include <ffi.h>";
    init_dlopen();
    init_dlsym();
)
