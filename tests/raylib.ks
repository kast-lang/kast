const ffi = std.ffi;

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
const Vector2 = type {
    .x :: Float32,
    .y :: Float32,
};
let DrawRectangleV :: (Vector2, Vector2, Color) -> () = (
    @unsafe_cast ffi.dlsym(raylib, "DrawRectangleV")
);
let ClearBackground :: Color -> () = (
    @unsafe_cast ffi.dlsym(raylib, "ClearBackground")
);
let GetFrameTime :: () -> Float32 = (
    @unsafe_cast ffi.dlsym(raylib, "GetFrameTime")
);
let DrawFPS :: (Int, Int) -> () = (
    @unsafe_cast ffi.dlsym(raylib, "DrawFPS")
);
let SetWindowState :: (UInt32) -> () = (
    @unsafe_cast ffi.dlsym(raylib, "SetWindowState")
);

const FLAG_WINDOW_RESIZEABLE :: UInt32 = 0x00000004;

const BLACK :: Color = { .r = 0, .b = 0, .g = 0, .a = 255 };
const WHITE :: Color = { .r = 255, .g = 255, .b = 255, .a = 255 };

const KEY_W :: Int = 87;
const KEY_A :: Int = 65;
const KEY_S :: Int = 83;
const KEY_D :: Int = 68;

SetWindowState(FLAG_WINDOW_RESIZEABLE);
InitWindow(800, 600, "hi");

let mut pos :: Vector2 = { .x = 400, .y = 300 };

while not WindowShouldClose() do (
    let delta_time = GetFrameTime();
    BeginDrawing();
    ClearBackground(BLACK);
    DrawRectangleV(pos, { .x = 20, .y = 20 }, WHITE);
    DrawFPS(0, 0);
    EndDrawing();
    let move_speed :: Float32 = 100;
    # debug.print[type _](pos);
    if IsKeyDown(KEY_W) then (
        pos.y -= move_speed * delta_time;
    );
    if IsKeyDown(KEY_A) then (
        pos.x -= move_speed * delta_time;
    );
    if IsKeyDown(KEY_S) then (
        pos.y += move_speed * delta_time;
    );
    if IsKeyDown(KEY_D) then (
        pos.x += move_speed * delta_time;
    );
);
