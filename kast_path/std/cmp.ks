module:

const Ordering = newtype oneof (
    | :Less
    | :Equal
    | :Greater
);

const compare = [T] (a :: &T, b :: &T) -> Ordering => (
    if a^ < b^ then :Less else if a^ > b^ then :Greater else :Equal
);

const less = [T] (lhs :: T, rhs :: T) -> Bool => (
    (@native "<" :: (T, T) -> Bool)(lhs, rhs)
);
const less_or_equal = [T] (lhs :: T, rhs :: T) -> Bool => (
    (@native "<=" :: (T, T) -> Bool)(lhs, rhs)
);
const equal = [T] (lhs :: T, rhs :: T) -> Bool => (
    (@native "==" :: (T, T) -> Bool)(lhs, rhs)
);
const not_equal = [T] (lhs :: T, rhs :: T) -> Bool => (
    (@native "!=" :: (T, T) -> Bool)(lhs, rhs)
);
const greater_or_equal = [T] (lhs :: T, rhs :: T) -> Bool => (
    (@native ">=" :: (T, T) -> Bool)(lhs, rhs)
);
const greater = [T] (lhs :: T, rhs :: T) -> Bool => (
    (@native ">" :: (T, T) -> Bool)(lhs, rhs)
);

const min = [T] (a :: T, b :: T) -> T => (
    if a < b then a else b
);
const max = [T] (a :: T, b :: T) -> T => (
    if a > b then a else b
);
