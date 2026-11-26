module:

const ffi = (
    module:

    const Cif = @opaque_type "ffi_cif";
    const Type = @opaque_type "ffi_type";
    const Abi = @opaque_type "ffi_abi";

    const prep_cif = (
        abi :: Abi,
        return_type :: &Type,
        args :: Slice.t[type (&Type)],
    ) -> Cif => (
        let mut cif :: Cif = @native "#uninitialized";
        let result :: @opaque_type "ffi_status" = @native ''
            ffi_prep_cif(\(&mut cif), \(abi), \(args.length), \(return_type), \(args.array))'';
        if @native "\(result) != FFI_OK" then (
            panic("prep_cif failed");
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
        @native "ffi_call(\(cif), \(f), \(return_value), \(args.array))";
    );
);
