module:

const Ordering = newtype oneof (
    | :Less
    | :Equal
    | :Greater
);

const impl_native = (
    T :: Ast,
) -> Ast => `(
    const compare = (lhs :: &$T, rhs :: &$T) -> std.cmp.Ordering => (
        if (@native "<" :: ($T, $T) -> Bool)(lhs^, rhs^) then (
            :Less
        ) else if (@native ">" :: ($T, $T) -> Bool)(lhs^, rhs^) then (
            :Greater
        ) else (
            :Equal
        )
    );
    const equal = (lhs :: &$T, rhs :: &$T) -> Bool => (
        (@native "==" :: ($T, $T) -> Bool)(lhs^, rhs^)
    );
);

const compare = [T] (a :: &T, b :: &T) -> Ordering => (
    T.compare(a, b)
);

const less = [T] (lhs :: &T, rhs :: &T) -> Bool => (
    match compare(lhs, rhs) with (
        | :Less => true
        | _ => false
    )
);
const less_or_equal = [T] (lhs :: &T, rhs :: &T) -> Bool => (
    match compare(lhs, rhs) with (
        | :Less => true
        | :Equal => true
        | _ => false
    )
);
const equal = [T] (lhs :: &T, rhs :: &T) -> Bool => (
    T.equal(lhs, rhs)
);
const not_equal = [T] (lhs :: &T, rhs :: &T) -> Bool => (
    not T.equal(lhs, rhs)
);
const greater_or_equal = [T] (lhs :: &T, rhs :: &T) -> Bool => (
    match compare(lhs, rhs) with (
        | :Greater => true
        | :Equal => true
        | _ => false
    )
);
const greater = [T] (lhs :: &T, rhs :: &T) -> Bool => (
    match compare(lhs, rhs) with (
        | :Greater => true
        | _ => false
    )
);

const min = [T] (a :: T, b :: T) -> T => (
    if a < b then a else b
);
const max = [T] (a :: T, b :: T) -> T => (
    if a > b then a else b
);
