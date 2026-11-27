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
let SetTargetFPS :: Int -> () = (
    @unsafe_cast ffi.dlsym(raylib, "SetTargetFPS")
);
let IsKeyPressed :: Int -> Bool = (
    @unsafe_cast ffi.dlsym(raylib, "IsKeyPressed")
);
let IsKeyDown :: Int -> Bool = (
    @unsafe_cast ffi.dlsym(raylib, "IsKeyDown")
);
const Color = type {
    .r :: UInt8,
    .g :: UInt8,
    .b :: UInt8,
    .a :: UInt8,
};

let DrawRectangle :: (Int, Int, Int, Int, Color) -> () = (
    @unsafe_cast ffi.dlsym(raylib, "DrawRectangle")
);

let ClearBackground :: Color -> () = (
    # let ClearBackground :: (color :: Color) -> () = (
    @unsafe_cast ffi.dlsym(raylib, "ClearBackground")
);

const KEY_W = 87;
const KEY_A = 65;
const KEY_S = 83;
const KEY_D = 68;

InitWindow(800, 600, "hi");
SetTargetFPS(60);

let mut x = 400;
let mut y = 300;

while not WindowShouldClose() do (
    BeginDrawing();
    ClearBackground({ .r = 0, .b = 0, .g = 0, .a = 255 });
    DrawRectangle(x, y, 20, 20, { .r = 255, .g = 255, .b = 255, .a = 255 });
    EndDrawing();
    let move_speed = 1;
    if IsKeyDown(KEY_W) then (
        y -= move_speed;
    );
    if IsKeyDown(KEY_A) then (
        x -= move_speed;
    );
    if IsKeyDown(KEY_S) then (
        y += move_speed;
    );
    if IsKeyDown(KEY_D) then (
        x += move_speed;
    );
);
