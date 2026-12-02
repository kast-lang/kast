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
