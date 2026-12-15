module:

const add = [T] (a :: T, b :: T) -> T => (
    (@native "+" :: (T, T) -> T)(a, b)
);
const sub = [T] (a :: T, b :: T) -> T => (
    (@native "-" :: (T, T) -> T)(a, b)
);
const mul = [T] (a :: T, b :: T) -> T => (
    (@native "*" :: (T, T) -> T)(a, b)
);
const div = [T] (a :: T, b :: T) -> T => (
    (@native "/" :: (T, T) -> T)(a, b)
);
const mod = [T] (a :: T, b :: T) -> T => (
    (@native "%" :: (T, T) -> T)(a, b)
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
