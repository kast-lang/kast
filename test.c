#include <dlfcn.h>
#include <ffi.h>
#include <raylib.h>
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
    void (*exit)(int);
} libc;

libc LIBC;

void load_libc(void) {
    LIBC.lib = open_dynlib("libc.so.6");
    LIBC.write = load_symbol(LIBC.lib, "write");
    LIBC.printf = load_symbol(LIBC.lib, "printf");
    LIBC.exit = load_symbol(LIBC.lib, "exit");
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

ffi_cif prep_exit_cif(void) {
    ffi_cif cif;
    if (sizeof(size_t) != 8) {
        exit(33);
    }
    ffi_type arg_ty = ffi_type_sint;
    ffi_type** cif_args = malloc(sizeof(ffi_type*) * 1);
    cif_args[0] = &arg_ty;
    if (ffi_prep_cif(&cif, FFI_DEFAULT_ABI, 1, &ffi_type_void, cif_args)
        != FFI_OK) {
        exit(22);
    }
    free(cif_args);
    return cif;
}

int main(int argc, const char* argv[]) {
    ffi_get_struct_offsets int64_t x = 0;
    int32_t* xx = (int32_t*)&x;
    *xx = -5;
    x = x << 32 >> 32;
    printf("%lld\n", x);
    exit(0);

    printf("%zu\n", sizeof(ffi_arg));
    load_libc();
    {
        // LIBC.exit(67);
        ffi_cif cif = prep_exit_cif();
        load_raylib();
        int six_seven = 67;
        void* args[] = {&six_seven};
        ffi_call(&cif, (void*)LIBC.exit, NULL, args);
    }

    load_raylib();
    {
        ffi_cif cif;
        if (sizeof(size_t) != 8) {
            exit(33);
        }
        ffi_type* cif_args[] = {
            &ffi_type_sint,
            &ffi_type_pointer,
            &ffi_type_uint64,
        };
        if (ffi_prep_cif(&cif, FFI_DEFAULT_ABI, 3, &ffi_type_sint64, cif_args)
            != FFI_OK) {
            exit(22);
        }
        int fd = fileno(stdout);
        void* data = "Hello\n";
        size_t len = strlen(data);
        void* args[] = {&fd, &data, &len};
        ssize_t ret;
        ffi_call(&cif, (void*)LIBC.write, &ret, args);
        ffi_call(&cif, (void*)LIBC.write, &ret, NULL);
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
