const Option = [T] newtype oneof (
    | :None
    | :Some T
);

impl Option as module (
    const unwrap = [T] (self :: Option[T]) -> T => (
        match self with (
            | :None => panic.panic("Tried to unwrap :None")
            | :Some value => value
        )
    );

    const unwrap_or = [T] (
        self :: Option[T],
        default :: T,
    ) -> T => (
        match self with (
            | :None => default
            | :Some value => value
        )
    );

    const unwrap_or_else = [T] (
        self :: Option[T],
        default :: () -> T,
    ) -> T => (
        match self with (
            | :None => default()
            | :Some value => value
        )
    );

    const map = [T, U] (self :: Option[T], f :: T -> U) -> Option[U] => (
        match self with (
            | :None => :None
            | :Some x => :Some f(x)
        )
    );

    const as_ref = [T] (self :: &Option[T]) -> Option[type (&T)] => (
        match self^ with (
            | :None => :None
            | :Some ref x => :Some x
        )
    );

    const as_mut = [T] (self :: &mut Option[T]) -> Option[type (&mut T)] => (
        match self^ with (
            | :None => :None
            | :Some ref mut x => :Some x
        )
    );

    const claimed = [T] (self :: Option[type (&T)]) -> Option[T] => (
        match self with (
            | :None => :None
            | :Some &value => :Some value
        )
    );

    const union_with = [T] (
        a :: Option[T],
        b :: Option[T],
        f :: (T, T) -> T,
    ) -> Option[T] => (
        match a with (
            | :None => b
            | :Some a => match b with (
                | :None => :Some a
                | :Some b => :Some f(a, b)
            )
        )
    );
);
