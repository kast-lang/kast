module:

const std = @current_scope;
include "./syntax_impl.ks";

const Type :: type = @native "type Type";
const Bool :: Type = @native "type Bool";

const Int :: Type = @native "type Int";
const UInt :: Type = @native "type UInt";

const Int8 :: Type = @native "type Int8";
const Int16 :: Type = @native "type Int16";
const Int32 :: Type = @native "type Int32";
const Int64 :: Type = @native "type Int64";
const UInt8 :: Type = @native "type UInt8";
const UInt16 :: Type = @native "type UInt16";
const UInt32 :: Type = @native "type UInt32";
const UInt64 :: Type = @native "type UInt64";

const Float :: Type = @native "type Float";
const Float32 :: Type = @native "type Float32";
const Float64 :: Type = @native "type Float64";

const Ast :: Type = @native "type Ast";

include "./option.ks";
const iter = include "./iter.ks";

const op = include "./op.ks";
const cmp = include "./cmp.ks";

include "./char.ks";
include "./string.ks";

const io = include "./io.ks";
const random = include "./random.ks";
const debug = include "./debug.ks";
const ffi = include "./ffi.ks";
const fs = include "./fs.ks";
const path = include "./path.ks";
const collections = include "./collections/_lib.ks";
const panic = include "./panic.ks";
const range = include "./range.ks";
const sys = include "./sys.ks";

-- TODO move closer to type defs
const impl_primitive_number_type = (
    T :: Ast,
    .bit_ops :: Bool,
) -> Ast => `(
    impl $T as module (
        $(std.op.impl_add(T));
        $(std.op.impl_sub(T));
        $(std.op.impl_mul(T));
        $(std.op.impl_div(T));
        $(std.op.impl_mod(T));
        $(
            if bit_ops then (
                std.op.impl_bit_ops(T)
            ) else `()
        );
        $(std.cmp.impl_native(T));
    );
);
impl Bool as module (
    include_ast std.cmp.impl_native(`(Bool));
);
include_ast impl_primitive_number_type(`(Int), .bit_ops = true);
include_ast impl_primitive_number_type(`(UInt), .bit_ops = true);
include_ast impl_primitive_number_type(`(Int8), .bit_ops = true);
include_ast impl_primitive_number_type(`(Int16), .bit_ops = true);
include_ast impl_primitive_number_type(`(Int32), .bit_ops = true);
include_ast impl_primitive_number_type(`(Int64), .bit_ops = true);
include_ast impl_primitive_number_type(`(UInt8), .bit_ops = true);
include_ast impl_primitive_number_type(`(UInt16), .bit_ops = true);
include_ast impl_primitive_number_type(`(UInt32), .bit_ops = true);
include_ast impl_primitive_number_type(`(UInt64), .bit_ops = true);
include_ast impl_primitive_number_type(`(Float), .bit_ops = false);
include_ast impl_primitive_number_type(`(Float32), .bit_ops = false);
include_ast impl_primitive_number_type(`(Float64), .bit_ops = false);
