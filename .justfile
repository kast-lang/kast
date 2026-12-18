default:
    echo Hello there!
    just --list

[arg("sanitize", long, value="--sanitize")]
[arg("continuous", long="continuous", value="--continuous")]
build sanitize="" continuous="" main="src/cli/_main.ks" name="kast":
    mkdir -p target
    # flock --exclusive target 
    time ${KAST_BIN:-kast-bootstrap} compile \
        {{continuous}} \
        --target c \
        --output target/{{name}}.c \
        --post-compile-cmd 'just post-build {{sanitize}} target/{{name}}.c target/{{name}}.exe' \
        {{main}}

build-release:
    CFLAGS='-g -O3 -lbacktrace -lffi -lm' just build
    cp target/kast.exe target/kast-release.exe

[arg("sanitize", long, value="-fsanitize=address,leak,undefined -fno-sanitize-recover=all")]
post-build sanitize="" src="target/kast.c" out="target/kast.exe":
    ${KAST_BIN:-kast-bootstrap} cc {{sanitize}} {{src}} -o {{out}}

raylib-to-c:
    kast mini \
        compile --target c \
        --prepend kast_path/mini/backends/c/runtime.c \
        kast_path/mini/backends/c/runtime.mks \
        tests/raylib/bindings.mks \
        tests/raylib/main.mks \
        > target/compiled.c

raylib *args:
    just raylib-to-c
    clang target/compiled.c -o target/compiled -lraylib -lgc
    ./target/compiled {{args}}

raylib-web *args:
    just raylib-to-c
    emcc target/compiled.c \
        $RAYLIB_WEB \
        -o target/index.html \
        -I. -I $RAYLIB/include \
        -Os \
        -s USE_GLFW=3 \
        -s ASYNCIFY \
        --preload-file logo.png \
        -s TOTAL_STACK=64MB \
        -s INITIAL_MEMORY=128MB \
        -s ASSERTIONS \
        -DPLATFORM_WEB
    caddy file-server --listen 127.0.0.1:8081 --root target

#--shell-file ../shell.html \

compile-c path:
    kast mini \
        compile --target c \
        --prepend kast_path/mini/backends/c/runtime.c \
        tests/mini/runtime/c.mks \
        kast_path/mini/backends/c/runtime.mks \
        {{path}} \
        > target/compiled.c
    just gcc target/compiled.c -o target/compiled

gcc *args:
    gcc {{args}} \
        -Ideps/minicoro \
        -lgc \
        -ggdb \
        -fanalyzer \
        -fsanitize=address \
        -fsanitize=undefined 

c path *args:
    just compile-c {{path}}
    ./target/compiled {{args}}

js path *args:
    kast mini \
        compile --target js \
        --prepend tests/mini/runtime/js.js \
        tests/mini/runtime/js.mks \
        src/mini/backends/javascript/runtime.mks \
        {{path}} \
        > target/compiled.mjs
    node target/compiled.mjs {{args}}

[arg("build", long, value="just build")]
test build="":
    {{build}}
    fd --type file --extension ks --exec-batch kast tokenize > /dev/null
    kast parse-syntax-rules tests/syntax/simple.ks > /dev/null
    kast parse-syntax-rules kast_path/*/syntax.ks > /dev/null
    kast parse-json tests/json/*.json > /dev/null
    kast parse-json --use-kast-parser tests/json/*.json > /dev/null
    fd --exclude '**/doesnt-parse/*' --type file --extension ks --exec-batch kast parse > /dev/null
    # fd --exclude '**/doesnt-parse/*' --type file --extension ks --exec-batch kast mini parse > /dev/null

lsp-stress-test *args:
    kast-bootstrap run --target c lsp-stress-test/main.ks {{args}} | kast lsp
