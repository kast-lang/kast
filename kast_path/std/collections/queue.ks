const Queue = [T] newtype {
    # TODO ring
    .front :: Stack[T],
    .back :: Stack[T],
};

impl Queue as module (
    const new = [T] () -> Queue[T] => {
        .front = Stack.new(),
        .back = Stack.new(),
    };

    const push = [T] (self :: &mut Queue[T], value :: T) -> () => (
        &mut self^.back |> Stack.push(value);
    );

    const pop = [T] (self :: &mut Queue[T]) -> Option[T] => (
        match &mut self^.front |> Stack.pop with (
            | :Some value => :Some value
            | :None => (
                while &mut self^.back |> Stack.pop is :Some value do (
                    &mut self^.front |> Stack.push(value);
                );
                &mut self^.front |> Stack.pop
            )
        )
    );

    const length = [T] (self :: &Queue[T]) -> Int => (
        Stack.length(&self^.front) + Stack.length(&self^.back)
    );
);
