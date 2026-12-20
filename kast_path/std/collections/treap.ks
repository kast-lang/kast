const Treap = [T] Treap.BinaryTree[Treap.Node[T]];
impl Treap as module (
    const BinaryTree = [T] newtype {
        .arena :: &mut ArrayList[BinaryTree.Node[T]],
        .root :: Option[Int],
    };
    impl BinaryTree as module (
        const Node = [T] newtype {
            .left :: Option[Int],
            .right :: Option[Int],
            .data :: T,
        };
    );

    const Arena = [T] ArrayList[BinaryTree.Node[Treap.Node[T]]];

    const Node = [T] newtype {
        .data :: T,
        .priority :: Int,
    };

    const SplitBehavior = newtype oneof (
        | :Left
        | :Right
    );
    const FindBehavior = newtype oneof (
        | :Left
        | :Here
        | :Right
    );

    const new = [T] (
        arena :: &mut Arena[T],
    ) -> Treap[T] => {
        .arena,
        .root = :None,
    };
    const singleton = [T] (
        data :: T,
        .arena :: &mut Arena[T],
    ) -> Treap[T] => {
        .arena,
        .root = :Some (
            let index = &arena^ |> ArrayList.length;
            arena |> ArrayList.push_back({
                .data = {
                    .data,
                    .priority = std.random.gen_range(0, 1000000),
                },
                .left = :None,
                .right = :None,
            });
            index
        ),
    };
    const join_impl = [T] (
        arena :: &mut Arena[T],
        left :: Option[Int],
        right :: Option[Int],
    ) -> Option[Int] => with_return (
        let left_index = left |> Option.unwrap_or_else(() => return right);
        let right_index = right |> Option.unwrap_or_else(() => return left);
        let left_node = &mut arena^.mut[left_index];
        let right_node = &mut arena^.mut[right_index];
        if left_node^.data.priority > right_node^.data.priority then (
            left_node^.right = join_impl(arena, left_node^.right, right);
            left
        ) else (
            right_node^.left = join_impl(arena, left, right_node^.left);
            right
        )
    );
    const join = [T] (
        a :: Treap[T],
        b :: Treap[T],
    ) -> Treap[T] => (
        {
            .arena = a.arena,
            .root = join_impl(a.arena, a.root, b.root),
        }
    );
    const split_impl = [T] (
        arena :: &mut Arena[T],
        root :: Option[Int],
        f :: &BinaryTree.Node[Treap.Node[T]] -> SplitBehavior,
    ) -> { Option[Int], Option[Int] } => (
        match root with (
            | :None => { :None, :None }
            | :Some root_index => (
                let node = &mut arena^.mut[root_index];
                match f(&node^) with (
                    | :Left => (
                        let { right_left, right_right } :: { _, _ } = split_impl(
                            arena, node^.right, f
                        );
                        node^.right = :None;
                        {
                            join_impl(arena, root, right_left),
                            right_right,
                        }
                    )
                    | :Right => (
                        let { left_left, left_right } :: { _, _ } = split_impl(
                            arena, node^.left, f
                        );
                        node^.left = :None;
                        {
                            left_left,
                            join_impl(arena, left_right, root),
                        }
                    )
                )
            )
        )
    );
    const split = [T] (
        self :: Treap[T],
        f :: &BinaryTree.Node[Treap.Node[T]] -> SplitBehavior,
    ) -> { Treap[T], Treap[T] } => (
        let { left, right } :: { _, _ } = split_impl(self.arena, self.root, f);
        {
            { .arena = self.arena, .root = left },
            { .arena = self.arena, .root = right },
        }
    );
    const find_impl = [T] (
        arena :: &Arena[T],
        root :: Option[Int],
        f :: &BinaryTree.Node[Treap.Node[T]] -> FindBehavior,
    ) -> Option[type (&T)] => (
        match root with (
            | :None => :None
            | :Some root => (
                let node = &arena^.[root];
                match f(node) with (
                    | :Here => :Some &node^.data.data
                    | :Left => find_impl(arena, node^.left, f)
                    | :Right => find_impl(arena, node^.right, f)
                )
            )
        )
    );
    const find = [T] (
        self :: &Treap[T],
        f :: &BinaryTree.Node[Treap.Node[T]] -> FindBehavior,
    ) -> Option[type (&T)] => (
        find_impl(&self^.arena^, self^.root, f)
    );

    const find_mut_impl = [T] (
        arena :: &mut Arena[T],
        root :: Option[Int],
        f :: &BinaryTree.Node[Treap.Node[T]] -> FindBehavior,
    ) -> Option[type (&mut T)] => (
        match root with (
            | :None => :None
            | :Some root => (
                let node = &mut arena^.[root];
                match f(&node^) with (
                    | :Here => :Some &mut node^.data.data
                    | :Left => find_mut_impl(arena, node^.left, f)
                    | :Right => find_mut_impl(arena, node^.right, f)
                )
            )
        )
    );
    const find_mut = [T] (
        self :: &mut Treap[T],
        f :: &BinaryTree.Node[Treap.Node[T]] -> FindBehavior,
    ) -> Option[type (&mut T)] => (
        find_mut_impl(&mut self^.arena^, self^.root, f)
    );

    const iter_impl = [T] (
        arena :: &mut Arena[T],
        root :: Option[Int],
        consumer :: &T -> (),
    ) => (
        match root with (
            | :None => ()
            | :Some root_index => (
                let node = &arena^.[root_index];
                iter_impl(arena, node^.left, consumer);
                consumer(&node^.data.data);
                iter_impl(arena, node^.right, consumer);
            )
        )
    );
    const iter = [T] (self :: &Treap[T]) -> std.iter.Iterable[type (&T)] => {
        .iter = @move consumer => (
            iter_impl(self^.arena, self^.root, consumer)
        ),
    };

    const into_iter_impl = [T] (
        arena :: &mut Arena[T],
        root :: Option[Int],
        consumer :: T -> (),
    ) => (
        match root with (
            | :None => ()
            | :Some root_index => (
                let node = &arena^.[root_index];
                into_iter_impl(arena, node^.left, consumer);
                consumer(node^.data.data);
                into_iter_impl(arena, node^.right, consumer);
            )
        )
    );
    const into_iter = [T] (self :: Treap[T]) -> std.iter.Iterable[T] => {
        .iter = @move consumer => (
            into_iter_impl(self.arena, self.root, consumer)
        ),
    };
);
