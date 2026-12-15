const ffi = std.ffi;

let libc = ffi.dlopen("libc.so.6");

let printf :: String -> Int = @unsafe_cast ffi.dlsym(libc, "printf");

printf("Hello, ffi!\n");

let lib = ffi.dlopen("tests/ffi.so");
let add :: (Int, Int) -> Int = @unsafe_cast ffi.dlsym(lib, "add");

debug.print(add(6, -7));
printf("\n");
