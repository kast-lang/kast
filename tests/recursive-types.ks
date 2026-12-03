module:

const Foo = type {
    .inner :: ArrayList.t[Foo],
};

let foo :: Foo = { .inner = ArrayList.new[Foo]() };

debug.println(foo);
