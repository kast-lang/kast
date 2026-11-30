const Treap = (
    module:

    const Node = [Key, Priority, Data] type {
        .key :: Key,
        .priority :: Priority,
        .data :: Data,
    };

    const t = [Key, Priority, Data] type (
        | :Empty
        | :Node Treap.Node[Key, Priority, Data]
    );
);
