module:

const impl_unary_op = (
    T :: Ast,
    .method_name :: Ast,
    .native_name :: Ast,
) -> Ast => `(
    const $method_name :: $T -> $T = @native $native_name;
);

const impl_binary_op = (
    T :: Ast,
    .method_name :: Ast,
    .native_name :: Ast,
) -> Ast => `(
    const $method_name :: ($T, $T) -> $T = @native $native_name;
);

const impl_add = (T :: Ast) -> Ast => (
    impl_binary_op(
        T,
        .method_name = `(op_add),
        .native_name = `("+"),
    )
);
const add = [T] (a :: T, b :: T) -> T => (
    T.op_add(a, b)
);

const impl_sub = (T :: Ast) -> Ast => (
    impl_binary_op(
        T,
        .method_name = `(op_sub),
        .native_name = `("-"),
    )
);
const sub = [T] (a :: T, b :: T) -> T => (
    (@native "-" :: (T, T) -> T)(a, b)
);

const impl_mul = (T :: Ast) -> Ast => (
    impl_binary_op(
        T,
        .method_name = `(op_mul),
        .native_name = `("*"),
    )
);
const mul = [T] (a :: T, b :: T) -> T => (
    (@native "*" :: (T, T) -> T)(a, b)
);

const impl_div = (T :: Ast) -> Ast => (
    impl_binary_op(
        T,
        .method_name = `(op_div),
        .native_name = `("/"),
    )
);
const div = [T] (a :: T, b :: T) -> T => (
    (@native "/" :: (T, T) -> T)(a, b)
);

-- TODO rename to rem?
const impl_mod = (T :: Ast) -> Ast => (
    impl_binary_op(
        T,
        .method_name = `(op_mod),
        .native_name = `("%"),
    )
);
const mod = [T] (a :: T, b :: T) -> T => (
    (@native "%" :: (T, T) -> T)(a, b)
);

const impl_bit_ops = (T :: Ast) -> Ast => `(
    $(impl_binary_op(
        T,
        .method_name = `(op_bit_and),
        .native_name = `("bit_and"),
    ));
    $(impl_binary_op(
        T,
        .method_name = `(op_bit_or),
        .native_name = `("bit_or"),
    ));
    $(impl_binary_op(
        T,
        .method_name = `(op_bit_xor),
        .native_name = `("bit_xor"),
    ));
    $(impl_unary_op(
        T,
        .method_name = `(op_bit_not),
        .native_name = `("bit_not"),
    ));
    $(impl_binary_op(
        T,
        .method_name = `(op_bit_shift_left),
        .native_name = `("bit_shift_left"),
    ));
    $(impl_binary_op(
        T,
        .method_name = `(op_bit_shift_right),
        .native_name = `("bit_shift_right"),
    ));
);
const bit_and = [T] (a :: T, b :: T) -> T => (
    (@native "bit_and" :: (T, T) -> T)(a, b)
);
const bit_or = [T] (a :: T, b :: T) -> T => (
    (@native "bit_or" :: (T, T) -> T)(a, b)
);
const bit_xor = [T] (a :: T, b :: T) -> T => (
    (@native "bit_xor" :: (T, T) -> T)(a, b)
);
const bit_not = [T] (x :: T) -> T => (
    (@native "bit_not" :: T -> T)(x)
);
const bit_shift_left = [T] (a :: T, b :: T) -> T => (
    (@native "bit_shift_left" :: (T, T) -> T)(a, b)
);
const bit_shift_right = [T] (a :: T, b :: T) -> T => (
    (@native "bit_shift_right" :: (T, T) -> T)(a, b)
);
