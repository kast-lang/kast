module:

const t = [T] newtype {
    .list :: ArrayList.t[T],
};

const new = [T] () -> Stack.t[T] => {
    .list = ArrayList.new(),
};

const push = [T] (self :: &mut Stack.t[T], value :: T) -> () => (
    &mut self^.list |> ArrayList.push_back(value);
);

const pop = [T] (self :: &mut Stack.t[T]) -> Option.t[T] => (
    &mut self^.list |> ArrayList.pop_back
);
