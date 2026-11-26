let libc = ffi.dlopen("libc.so.6");

let printf :: String -> Int = @unsafe_cast ffi.dlsym(libc, "printf");

debug.print(printf("Hello, ffi!\n"));
debug.print(123);

let exit :: Int -> () = @unsafe_cast ffi.dlsym(libc, "exit");
exit(67);
