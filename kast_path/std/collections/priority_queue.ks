const PriorityQueue = [T] newtype {
    .compare :: (&T, &T) -> cmp.Ordering,
    .inner :: Treap[T],
};
impl PriorityQueue as module (
    const new_with_compare = [T] (
        compare :: (&T, &T) -> cmp.Ordering,
    ) -> PriorityQueue[T] => {
        .compare,
        .inner = Treap.new(&mut ArrayList.new()),
    };
    const new = [T] () -> PriorityQueue[T] => (
        new_with_compare(cmp.compare[T])
    );
    const new_with_key = [T, K] (key :: &T -> K) -> PriorityQueue[T] => (
        new_with_compare(@move (a, b) => cmp.compare(&key(a), &key(b)))
    );
    const pop = [T] (self :: &mut PriorityQueue[T]) -> Option[T] => (
        let mut found_rightmost = false;
        let { rest, highest_priority } :: { _, _ } = Treap.split(
            self^.inner, node => with_return (
                if found_rightmost then return :Left;
                match node^.right with (
                    | :Some _ => :Left
                    | :None => (
                        found_rightmost = true;
                        :Right
                    )
                )
            )
        );
        self^.inner = rest;
        match highest_priority.root with (
            | :None => :None
            | :Some root => :Some highest_priority.arena^.[root].data.data
        )
    );
    const push = [T] (
        self :: &mut PriorityQueue[T],
        entry :: T,
    ) => (
        let { less, greater_or_equal } :: { _, _ } = Treap.split(self^.inner, node => (
            match self^.compare(&node^.data.data, &entry) with (
                | :Less => :Left
                | :Equal => :Right
                | :Greater => :Right
            )
        ));
        let { equal, greater } :: { _, _ } = Treap.split(greater_or_equal, node => (
            match self^.compare(&node^.data.data, &entry) with (
                | :Less => panic.panic("unreachable")
                | :Equal => :Left
                | :Greater => :Right
            )
        ));
        let new_node = Treap.singleton(
            entry,
            .arena = less.arena,
        );
        self^.inner = Treap.join(
            less,
            Treap.join(
                Treap.join(
                    equal,
                    new_node,
                ),
                greater,
            )
        );
    );
);
