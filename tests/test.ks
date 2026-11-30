const foo = (a, .b) => (
    debug.print(a);
    debug.print(b);
);

foo(1, .b = "123");
