const Option = [T] newtype oneof (
    | :None
    | :Some T
);

impl Option as module (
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
);
