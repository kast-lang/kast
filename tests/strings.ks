let s = "Hello, 🦄!";
for ic in std.String_iteri(s) do (
    debug.print[type _](ic);
    print("\n");
);
