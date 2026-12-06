module:

const t = [T] newtype {
    # TODO ring
    .front :: Stack.t[T],
    .back :: Stack.t[T],
};

const new = [T] () -> Queue.t[T] => {
    .front = Stack.new(),
    .back = Stack.new(),
};

const push = [T] (self :: &mut Queue.t[T], value :: T) -> () => (
    &mut self^.back |> Stack.push(value);
);

const pop = [T] (self :: &mut Queue.t[T]) -> Option.t[T] => (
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
