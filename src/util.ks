use std.rc.Rc;
use std.collections.OrdMap;

module:

const compare_rc_ptr = [T] (a :: &Rc.t[T], b :: &Rc.t[T]) -> std.cmp.Ordering => (
    const ip = @opaque_type "uintptr_t";
    let a :: ip = @native "(uintptr_t)\(a)->data";
    let b :: ip = @native "(uintptr_t)\(b)->data";
    if @native "\(a) < \(b)" then (
        :Less
    ) else if @native "\(a) > \(b)" then (
        :Greater
    ) else (
        :Equal
    )
);

const MaybeBoth = [A, B] newtype (
    | :Left A
    | :Right B
    | :Both { A, B }
);

const unsafe_cast = [T, U] (x :: T) -> U => (
    @native "\(x)"
);

const single_element_list = [T] (x :: T) -> ArrayList.t[T] => (
    let mut result = ArrayList.new();
    &mut result |> ArrayList.push_back(x);
    result
);

# TODO move somewhere
const compare_option_with = [T] (
    a :: &Option.t[T],
    b :: &Option.t[T],
    .compare :: std.cmp.Compare[T],
) -> std.cmp.Ordering => (
    match { a, b } with (
        | { &(:None), &(:None) } => :Equal
        | { &(:None), &(:Some _) } => :Less
        | { &(:Some _), &(:None) } => :Greater
        | { &(:Some ref a), &(:Some ref b) } => compare(a, b)
    )
);
const compare_option = [T] (
    a :: &Option.t[T],
    b :: &Option.t[T],
) -> std.cmp.Ordering => (
    compare_option_with(a, b, .compare = std.cmp.compare[T])
);
const compare_array_list_with = [T] (
    a :: &ArrayList.t[T],
    b :: &ArrayList.t[T],
    .compare_element :: std.cmp.Compare[T],
) -> std.cmp.Ordering => with_return (
    let a_len = a |> ArrayList.length;
    let b_len = b |> ArrayList.length;
    let mut i = 0;
    while i < a_len or i < b_len do (
        if i >= a_len then (
            return :Less;
        );
        if i >= b_len then (
            return :Greater;
        );
        match compare_element(&a^.[i], &b^.[i]) with (
            | :Equal => ()
            | other => return other
        );
        i += 1;
    );
    :Equal
);

const compare_option_with = [T] (
    a :: &Option.t[T],
    b :: &Option.t[T],
    .compare_value :: std.cmp.Compare[T],
) => (
    match ({ a, b } :: { _, _ }) with (
        | { &(:None), &(:None) } => :Equal
        | { &(:None), &(:Some _) } => :Less
        | { &(:Some _), &(:None) } => :Greater
        | { &(:Some ref a), &(:Some ref b) } => compare_value(a, b)
    )
);

const compare_ord_map_with = [K, V] (
    a :: &OrdMap.t[K, V],
    b :: &OrdMap.t[K, V],
    .compare_value :: std.cmp.Compare[V],
) -> std.cmp.Ordering => with_return (
    let a_len = a |> OrdMap.length;
    let b_len = b |> OrdMap.length;
    match std.cmp.compare(&a_len, &b_len) with (
        | :Equal => ()
        | other => return other
    );
    for &{ .key = ref key_a, .value = _ } in a |> OrdMap.iter do (
        if b |> OrdMap.get(key_a) is :None then (
            for &{ .key = ref key_b, .value = _ } in b |> OrdMap.iter do (
                if a |> OrdMap.get(key_b) is :None then (
                    return std.cmp.compare(key_a, key_b);
                );
            );
            panic("couldnt find key in b not present in a")
        );
    );
    for &{ .key = ref key, .value = ref value_a } in a |> OrdMap.iter do (
        let value_b = b |> OrdMap.get(key) |> Option.unwrap;
        match compare_value(value_a, value_b) with (
            | :Equal => ()
            | other => return other
        );
    );
    :Equal
);

const ord_map_iter_zip_ensure_same_keys = [K, A, B] (
    a :: &OrdMap.t[K, A],
    b :: &OrdMap.t[K, B],
) -> Result.t[std.iter.Iterable[type { &K, &A, &B }], type {
    .only_a :: ArrayList.t[type (&K)],
    .only_b :: ArrayList.t[type (&K)],
}] => (
    let mut conflict = false;
    let mut only_a = ArrayList.new();
    let mut only_b = ArrayList.new();
    for { key, value } in ord_map_iter_zip(a, b) do (
        match value with (
            | :Left _ => (
                conflict = true;
                &mut only_a |> ArrayList.push_back(key)
            )
            | :Right _ => (
                conflict = true;
                &mut only_a |> ArrayList.push_back(key)
            )
            | :Both _ => ()
        )
    );
    if conflict then (
        :Error { .only_a, .only_b }
    ) else (
        :Ok {
            .iter = @move consumer => (
                for { key, value } in ord_map_iter_zip(a, b) do (
                    if value is :Both { a, b } then (
                        consumer({ key, a, b });
                    ) else (
                        panic("unreachable");
                    );
                );
            ),
        }
    )
);

const ord_map_iter_zip = [K, A, B] (
    a :: &OrdMap.t[K, A],
    b :: &OrdMap.t[K, B],
) -> std.iter.Iterable[type {
    type (&K),
    MaybeBoth[type (&A), type (&B)],
}] => {
    .iter = @move consumer => (
        for &{ .key = ref key, .value = ref value_a } in a |> OrdMap.iter do (
            let value_b = b
                |> OrdMap.get(key)
                |> Option.unwrap_or_else(() => (
                    consumer({ key, :Left value_a });
                    continue
                ));
            consumer({ key, :Both { value_a, value_b } });
        );
        for &{ .key = ref key, .value = ref value_b } in b |> OrdMap.iter do (
            if a |> OrdMap.get(key) is :None then (
                consumer({ key, :Right value_b });
            );
        );
    ),
};
