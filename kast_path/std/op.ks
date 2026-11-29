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
