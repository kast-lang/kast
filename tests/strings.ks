let s = "Hello, 🦄!";

for { i, c } in std.String_iteri(s) do (
    print("index = ");
    debug.print[type _](i);
    print("\n");
    print("char = ");
    debug.print[type _](c);
    print("\n");
);
