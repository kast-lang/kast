module:

const ffi = (
    module:

    const Cif = newtype {
        .raw :: @opaque_type "ffi_cif",
        .needs_return_ffi_arg :: Bool,
        .return_type :: Type,
        .args :: ArrayList.t[Type],
        .args_as_ptrs :: ArrayList.t[type (&Type)],
    };
    const Type = @opaque_type "ffi_type";
    const Abi = @opaque_type "ffi_abi";

    const prep_cif = (
        abi :: Abi,
        return_type :: Type,
        args :: ArrayList.t[type (Type)],
    ) -> Cif => (
        let mut cif :: Cif = {
            .raw = @native "#uninitialized",
            .needs_return_ffi_arg = false,
            .return_type,
            .args,
            .args_as_ptrs = ArrayList.new(),
        };
        for arg in &cif.args |> ArrayList.iter do (
            &mut cif.args_as_ptrs |> ArrayList.push_back(arg);
        );
        let result :: @opaque_type "ffi_status" = @native ''
            ffi_prep_cif(
                \(&mut cif.raw),
                \(abi),
                \(&cif.args |> ArrayList.length),
                \(&cif.return_type),
                \(&cif.args_as_ptrs)->buf)'';
        if @native "\(result) != FFI_OK" then (
            panic("prep_cif failed");
        );
        if @native "\(&cif.return_type)->type != FFI_TYPE_VOID" then (
            if @native "\(&cif.return_type)->size < sizeof(ffi_arg)" then (
                cif.needs_return_ffi_arg = true;
            );
        );
        cif
    );

    # ffi_call (ffi_cif *cif, void *fn, void *rvalue, void **avalues)
    const call = (
        cif :: &Cif,
        f :: std.target.c.void_ptr,
        return_value :: std.target.c.void_ptr,
        args :: Slice.t[std.target.c.void_ptr],
    ) => (
        if cif^.needs_return_ffi_arg then (
            let mut return_value_ffi_arg :: @opaque_type "ffi_arg" = @native "#uninitialized";
            @native "ffi_call(\(&cif^.raw), \(f), \(&mut return_value_ffi_arg), \(args.array))";
            @native "memcpy(\(return_value), \(&return_value_ffi_arg), \(&cif^.return_type)->size)";
        ) else (
            @native "ffi_call(\(&cif^.raw), \(f), \(return_value), \(args.array))";
        );
    );
);
