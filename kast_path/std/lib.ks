module:

# const std = @current_scope;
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

const Option = include "./option.ks";
const iter = include "./iter.ks";

include "./char.ks";
include "./string.ks";
const Ast :: Type = @native "type Ast";

const op = include "./op.ks";
const cmp = include "./cmp.ks";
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
