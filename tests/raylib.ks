let raylib = ffi.dlopen("libraylib.so");
let InitWindow :: (
    Int,
    Int,
    String,
) -> () = (
    @unsafe_cast ffi.dlsym(raylib, "InitWindow")
);
let WindowShouldClose :: () -> Bool = (
    @unsafe_cast ffi.dlsym(raylib, "WindowShouldClose")
);
let BeginDrawing :: () -> Bool = (
    @unsafe_cast ffi.dlsym(raylib, "BeginDrawing")
);
let EndDrawing :: () -> Bool = (
    @unsafe_cast ffi.dlsym(raylib, "EndDrawing")
);

const Color = type {
    .r :: UInt8,
    .g :: UInt8,
    .b :: UInt8,
    .a :: UInt8,
};

let ClearBackground :: Color -> () = (
    # let ClearBackground :: (color :: Color) -> () = (
    @unsafe_cast ffi.dlsym(raylib, "ClearBackground")
);

InitWindow(300, 300, "hi");
while not WindowShouldClose() do (
    BeginDrawing();
    ClearBackground({ .r = 200, .b = 200, .g = 255, .a = 255 });
    EndDrawing();
);
