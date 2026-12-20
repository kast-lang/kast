const OrdMap = [K, V] newtype {
    .compare :: (&K, &K) -> cmp.Ordering,
    .inner :: Treap[OrdMap.KV[K, V]],
};
impl OrdMap as module (
    const KV = [K, V] newtype {
        .key :: K,
        .value :: V,
    };

    const new_with_compare = [K, V] (
        compare :: (&K, &K) -> cmp.Ordering,
    ) -> OrdMap[K, V] => {
        .compare,
        .inner = Treap.new(&mut ArrayList.new()),
    };

    const new = [K, V] () -> OrdMap[K, V] => (
        new_with_compare(cmp.compare[K])
    );

    const set = [K, V] (
        self :: &mut OrdMap[K, V],
        key :: K,
        value :: V,
    ) => (
        let { less, greater_or_equal } :: { _, _ } = Treap.split(self^.inner, node => (
            let kv = &node^.data.data;
            match self^.compare(&kv^.key, &key) with (
                | :Less => :Left
                | :Equal => :Right
                | :Greater => :Right
            )
        ));
        let { equal, greater } :: { _, _ } = Treap.split(greater_or_equal, node => (
            let kv = &node^.data.data;
            match self^.compare(&kv^.key, &key) with (
                | :Less => panic.panic("unreachable")
                | :Equal => :Left
                | :Greater => :Right
            )
        ));
        let new_node = Treap.singleton[KV[K, V]](
            { .key, .value },
            .arena = less.arena,
        );
        self^.inner = Treap.join(less, Treap.join(new_node, greater));
    );

    const get = [K, V] (
        self :: &OrdMap[K, V],
        key :: &K,
    ) -> Option[type (&V)] => (
        Treap.find(&self^.inner, node => (
            let kv = &node^.data.data;
            match self^.compare(key, &kv^.key) with (
                | :Less => :Left
                | :Equal => :Here
                | :Greater => :Right
            )
        )) |> Option.map(kv => &kv^.value)
    );

    const get_mut = [K, V] (
        self :: &mut OrdMap[K, V],
        key :: &K,
    ) -> Option[type (&mut V)] => (
        Treap.find_mut(&mut self^.inner, node => (
            let kv = &node^.data.data;
            match self^.compare(key, &kv^.key) with (
                | :Less => :Left
                | :Equal => :Here
                | :Greater => :Right
            )
        )) |> Option.map(kv => &mut kv^.value)
    );

    const get_or_init = [K, V] (
        self :: &mut OrdMap[K, V],
        key :: K,
        init :: () -> V,
    ) -> &mut V => (
        if self |> get_mut(&key) is :Some existing then (
            existing
        ) else (
            self |> set(key, init());
            self |> get_mut(&key) |> Option.unwrap
        )
    );

    const iter = [K, V] (
        self :: &OrdMap[K, V],
    ) -> std.iter.Iterable[type (&KV[K, V])] => (
        Treap.iter(&self^.inner)
    );

    const into_iter = [K, V] (
        self :: OrdMap[K, V],
    ) -> std.iter.Iterable[KV[K, V]] => (
        Treap.into_iter(self.inner)
    );

    const from_iter = [K, V] (
        iter :: std.iter.Iterable[KV[K, V]],
        .compare :: (&K, &K) -> cmp.Ordering,
    ) -> OrdMap[K, V] => (
        let mut result = OrdMap.new_with_compare(compare);
        for ({ .key, .value } :: KV[_, _]) in iter do (
            set(&mut result, key, value);
        );
        result
    );
);
