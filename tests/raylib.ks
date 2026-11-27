let raylib = ffi.dlopen("libraylib.so");
let InitWindow :: (
    Int,
    Int,
    String,
) -> () = @unsafe_cast ffi.dlsym(raylib, "InitWindow");
let WindowShouldClose :: () -> Bool = @unsafe_cast ffi.dlsym(raylib, "WindowShouldClose");
let BeginDrawing :: () -> Bool = @unsafe_cast ffi.dlsym(raylib, "BeginDrawing");
let EndDrawing :: () -> Bool = @unsafe_cast ffi.dlsym(raylib, "EndDrawing");

const Color = type {
    .r :: UInt8,
    .g :: UInt8,
    .b :: UInt8,
    .a :: UInt8,
};

InitWindow(300, 300, "hi");
while not WindowShouldClose() do (
    BeginDrawing();
    # ClearBackground(RAYWHITE);
    EndDrawing();
);
