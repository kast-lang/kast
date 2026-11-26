let raylib = ffi.dlopen("libraylib.so");
let InitWindow :: (
    Int,
    Int,
    String,
) -> () = @unsafe_cast ffi.dlsym(raylib, "InitWindow");

InitWindow(300, 300, "hi");
@comment_out (
    print("window initialized\n");
    while not WindowShouldClose() do (
        BeginDrawing();
        # ClearBackground(RAYWHITE);
        EndDrawing();
    );
);
