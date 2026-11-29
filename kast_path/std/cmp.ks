module:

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
