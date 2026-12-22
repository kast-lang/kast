const Stack = [T] newtype {
    .list :: ArrayList[T],
};

impl Stack as module (
    const new = [T] () -> Stack[T] => {
        .list = ArrayList.new(),
    };

    const push = [T] (self :: &mut Stack[T], value :: T) -> () => (
        &mut self^.list |> ArrayList.push_back(value);
    );

    const pop = [T] (self :: &mut Stack[T]) -> Option[T] => (
        &mut self^.list |> ArrayList.pop_back
    );

    const length = [T] (self :: &Stack[T]) -> Int => (
        ArrayList.length(&self^.list)
    );
);
