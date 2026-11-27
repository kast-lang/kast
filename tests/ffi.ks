let libc = ffi.dlopen("libc.so.6");

let printf :: String -> Int = @unsafe_cast ffi.dlsym(libc, "printf");

printf("Hello, ffi!\n");

let exit :: Int -> () = @unsafe_cast ffi.dlsym(libc, "exit");

exit(0);
