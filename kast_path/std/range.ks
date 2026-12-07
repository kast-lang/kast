module:

# TODO
const T = Int;

const range = (start :: T, end :: T) -> iter.Iterable[T] => {
    .iter = @move consumer => (
        let mut i = start;
        while i < end do (
            consumer(i);
            i += 1;
        );
    ),
};

const reverse_range = (start :: T, end :: T) -> iter.Iterable[T] => {
    .iter = @move consumer => (
        let mut i = end;
        while i > start do (
            i -= 1;
            consumer(i);
        );
    ),
};
