use std.collections.OrdMap;

module:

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
