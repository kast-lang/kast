module:

const print = [T :: Type] (x :: T) -> () => (
    (@native "debug.print" :: T -> ())(x)
);

const println = [T :: Type] (x :: T) -> () => (
    debug.print(x);
    io.stderr.print("\n");
);
