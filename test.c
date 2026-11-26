#include <dlfcn.h>
#include <ffi.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

void* open_dynlib(const char* name) {
    void* lib = dlopen(name, RTLD_NOW);
    if (lib == NULL) {
        fprintf(stderr, "Failed to dlopen %s: %s\n", name, dlerror());
        exit(-1);
    }
    return lib;
}

void* load_symbol(void* lib, const char* name) {
    void* result = dlsym(lib, name);
    const char* err = dlerror();
    if (err != NULL) {
        fprintf(stderr, "Failed to dlsym %s: %s\n", name, err);
        exit(-1);
    }
    return result;
}

typedef struct {
    void* lib;
    ssize_t (*write)(int fd, const void* buf, size_t n);
    void (*printf)(const char* fmt, int x);
} libc;

libc LIBC;

void load_libc(void) {
    // LIBC.lib = open_dynlib("libc.so.6");
    // LIBC.write = load_symbol(LIBC.lib, "write");
    LIBC.write = load_symbol(RTLD_DEFAULT, "write");
    LIBC.printf = load_symbol(RTLD_DEFAULT, "printf");
}

void print(const char* s) {
    ssize_t res = LIBC.write(fileno(stdout), s, strlen(s));
    if (res == -1) {
        exit(-1);
    }
}

#include <stdbool.h>

typedef struct Color {
    unsigned char r;
    unsigned char g;
    unsigned char b;
    unsigned char a;
} Color;

Color RAYWHITE = {255, 255, 255, 255};

typedef struct {
    void* lib;
    void (*InitWindow)(int width, int height, const char* title);
    bool (*WindowShouldClose)(void);
    void (*BeginDrawing)(void);
    void (*EndDrawing)(void);
    void (*ClearBackground)(Color color);
} raylib_t;

raylib_t raylib;

void load_raylib(void) {
    void* lib = open_dynlib("libraylib.so");
    raylib.lib = lib;
    raylib.InitWindow = load_symbol(lib, "InitWindow");
    raylib.WindowShouldClose = load_symbol(lib, "WindowShouldClose");
    raylib.BeginDrawing = load_symbol(lib, "BeginDrawing");
    raylib.EndDrawing = load_symbol(lib, "EndDrawing");
    raylib.ClearBackground = load_symbol(lib, "ClearBackground");
}

int main(void) {
    load_libc();
    load_raylib();
    {
        int fd = fileno(stdout);
        void* data = "Hello\n";
        size_t len = strlen(data);
        void* args[] = {&fd, &data, &len};
        LIBC.write(fd, data, len);
    }
    LIBC.printf("int = %d\n", 123);
    return 0;
    print("start\n");
    raylib.InitWindow(300, 300, "hi");
    print("window initialized\n");
    while (!raylib.WindowShouldClose()) {
        raylib.BeginDrawing();
        raylib.ClearBackground(RAYWHITE);
        raylib.EndDrawing();
    }
    print("end\n");
    return 0;
}
