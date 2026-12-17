module:

const panic = [T] (message :: String) -> T => (
    std.io.stderr.print("PANIC: ");
    std.io.stderr.println(message);
    # TODO
    match 1 with (  )
);
