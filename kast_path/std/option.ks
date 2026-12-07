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
);
