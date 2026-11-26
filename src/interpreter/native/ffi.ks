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
        let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 1 then (
                panic("Expected 1 args");
            );
            let path = args.[0] |> expect_value.with_span.into_string;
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
            Rc.new({
                .shape = :NativeOpaque (@native "(size_t)\(lib)"),
                .ty = fn_ty^.result,
            })
        );
        Rc.new({
            .shape = :NativeFn {
                .name = :Some RcStr.allocate(name),
                .@"impl",
            },
            .ty = expected_ty,
        })
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.INT);
            &mut args |> ArrayList.push_back(Ty.INT);
            args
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
        let @"impl" = @move (args :: ArrayList.t[ValueWithSpan], .caller :: Span) -> Value => (
            if &args |> ArrayList.length != 2 then (
                panic("Expected 2 args");
            );
            let lib :: std.target.c.void_ptr = (
                let lib = args.[0] |> expect_value.with_span.into_native_opaque;
                @native "(void*)\(lib)"
            );
            let name = args.[1] |> expect_value.with_span.into_string;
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
            Rc.new({
                .shape = :NativeOpaque (@native "(size_t)\(result)"),
                .ty = fn_ty^.result,
            })
        );
        Rc.new({
            .shape = :NativeFn {
                .name = :Some RcStr.allocate(name),
                .@"impl",
            },
            .ty = expected_ty,
        })
    );
    let ty = Ty.new_inferred(:Fn Rc.new({
        .args = (
            let mut args = ArrayList.new();
            &mut args |> ArrayList.push_back(Ty.INT);
            &mut args |> ArrayList.push_back(Ty.INT);
            args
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
