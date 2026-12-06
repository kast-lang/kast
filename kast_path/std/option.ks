const Option = [T] newtype oneof (
    | :None
    | :Some T
);

impl Option as module (
    const unwrap = [T] (self :: Option[T]) -> T => (
    );
);
