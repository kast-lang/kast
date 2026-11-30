module:

const t = [T] ((@native "List")(T) :: Type);

# impl[T] ArrayList.t[T] as Drop = { ... };

const new = [T] () -> ArrayList.t[T] => @cfg (
    | target.name == "interpreter" => (@native "List.new")()
    | target.name == "c" => (
        @native "ArrayList_\(type T)_new(\(T))"
    )
    | target.name == "javascript" => @native "[]"
);
const with_capacity = [T] (capacity :: UInt32) -> ArrayList.t[T] => @cfg (
    | target.name == "interpreter" => (@native "List.new")()
    | target.name == "c" => (
        @native "ArrayList_\(type T)_with_capacity(\(T), \(capacity))"
    )
    | target.name == "javascript" => @native "[]"
);

const clone = [T] (self :: &ArrayList.t[T]) -> ArrayList.t[T] => (
    let mut result = new();
    for element in self |> iter do (
        &mut result |> push_back(element^);
    );
    result
);

const reserve = [T] (self :: &mut ArrayList.t[T], capacity :: UInt32) => @cfg (
    | target.name == "c" => (
        @native "ArrayList_\(type T)_reserve(\(self), \(capacity))";
    )
    | true => ()
);

const push_back = [T] (a :: &mut ArrayList.t[T], value :: T) -> () => @cfg (
    | target.name == "interpreter" => (@native "List.push_back")(a, value)
    | target.name == "c" => (
        @native "ArrayList_\(type T)_push_back(\(a), \(value))"
    )
    | target.name == "javascript" => @native "\(a^).push(\(value))"
);

# panics if `a` is empty
const pop_back = [T] (a :: &mut ArrayList.t[T]) -> T => @cfg (
    | target.name == "interpreter" => (@native "List.pop_back")(a)
    | target.name == "c" => (
        @native "ArrayList_\(type T)_pop_back(\(a))"
    )
    | target.name == "javascript" => @native "\(a^).pop()"
);
const from_iter = [T] (iter :: std.iter.Iterable[T]) -> ArrayList.t[T] => (
    let mut result = ArrayList.new();
    for x in iter do (
        &mut result |> ArrayList.push_back(x);
    );
    result
);
const into_iter = [T] (a :: ArrayList.t[T]) -> std.iter.Iterable[T] => {
    .iter = @move consumer => (
        for i in 0..length(&a) do (
            consumer((&a |> at(i))^)
        );
    ),
};
const iter = [T] (a :: &ArrayList.t[T]) -> std.iter.Iterable[type (&T)] => {
    .iter = @move consumer => (
        for i in 0..length(a) do (
            consumer(a |> at(i))
        );
    ),
};
const iter_mut = [T] (a :: &mut ArrayList.t[T]) -> std.iter.Iterable[type (&mut T)] => {
    .iter = @move consumer => (
        for i in 0..length(&a^) do (
            consumer(a |> at_mut(i))
        );
    ),
};
# panics if `idx` is out of bounds
const at = [T] (a :: &ArrayList.t[T], idx :: Int32) -> &T => @cfg (
    | target.name == "interpreter" => (@native "List.at")(a, idx)
    | target.name == "c" => (
        @native "&\(a)->buf[\(idx)]"
    )
    | target.name == "javascript" => @native "{get:()=>\(a^)[\(idx)]}"
);
# panics if `idx` is out of bounds
const at_mut = [T] (a :: &mut ArrayList.t[T], idx :: Int32) -> &mut T => @cfg (
    | target.name == "interpreter" => (@native "List.at")(a, idx)
    | target.name == "c" => (
        @native "&\(a)->buf[\(idx)]"
    )
    | target.name == "javascript" => @native "{get:()=>\(a^)[\(idx)],set:x=>{\(a^)[\(idx)]=x}}"
);
const length = [T] (a :: &ArrayList.t[T]) -> Int32 => @cfg (
    | target.name == "interpreter" => (@native "List.length")(a)
    | target.name == "c" => (
        @native "\(a)->length"
    )
    | target.name == "javascript" => @native "\(a^).length"
);
const to_string = [T] (a :: &ArrayList.t[T], t_to_string :: &T -> String) -> String => (
    let mut result = StringBuilder.new();
    &mut result |> StringBuilder.add_str("[");
    let mut i :: Int32 = 0;
    for x in iter(a) do (
        if i != 0 then (
            &mut result |> StringBuilder.add_str(", ");
        );
        &mut result |> StringBuilder.add_String(t_to_string(x));
        i += 1;
    );
    &mut result |> StringBuilder.add_str("]");
    result |> StringBuilder.into_string
);

const as_slice = [T] (self :: &ArrayList.t[T]) -> Slice.t[T] => @cfg (
    | target.name == "c" => {
        .length = ArrayList.length(self),
        .array = @native "\(self)->buf",
    }
    | true => panic("slices are C only atm")
);

const as_slice_mut = [T] (self :: &mut ArrayList.t[T]) -> Slice.mutable[T] => @cfg (
    | target.name == "c" => {
        .length = ArrayList.length(&self^),
        .array = @native "\(self)->buf",
    }
    | true => panic("slices are C only atm")
);

const sort_with = [T] (self :: &mut ArrayList.t[T], compare :: std.cmp.Compare[T]) => (
    self |> as_slice_mut |> Slice.sort_with(compare)
);

const sort = [T] (self :: &mut ArrayList.t[T]) => (
    self |> as_slice_mut |> Slice.sort
);
