module:

const Iterable = [T] type {
    .iter :: (T -> ()) -> (),
};

const enumerate = [T] (
    iter :: Iterable[T],
) -> Iterable[type { Int, T }] => {
    .iter = @move consumer => (
        let mut i = 0;
        for value in iter do (
            consumer({ i, value });
            i += 1;
        );
    ),
};

const skip = [T] (
    iter :: Iterable[T],
    skip :: Int,
) -> Iterable[T] => {
    .iter = @move consumer => (
        for { i, value } in iter |> enumerate[T] do (
            if i >= skip then (
                consumer(value)
            );
        );
    ),
};

const map = [T, U] (
    iter :: Iterable[T],
    f :: T -> U,
) -> Iterable[U] => {
    .iter = @move consumer => (
        for value in iter do (
            consumer(f(value));
        );
    ),
};

const limit = [T] (
    iter :: Iterable[T],
    n :: Int,
) -> Iterable[T] => {
    .iter = @move consumer => (
        for { i, value } in iter |> enumerate[T] do (
            if i >= n then (
                break;
            );
            consumer(value)
        );
    ),
};

const filter = [T] (
    iter :: Iterable[T],
    predicate :: &T -> Bool,
) -> Iterable[T] => {
    .iter = @move consumer => (
        for value in iter do (
            if predicate(&value) then (
                consumer(value);
            );
        );
    ),
};

const find_map = [T, U] (
    iter :: Iterable[T],
    f :: T -> Option[U],
) -> Option[U] => with_return (
    for value in iter do (
        if f(value) is :Some result then (
            return :Some result;
        );
    );
    :None
);
