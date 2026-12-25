const wasmtime = import "../_lib.ks";

let engine = wasmtime.Engine.new((
    let mut config = wasmtime.Config.new();
    -- TODO
    config
));
@defer wasmtime.Engine.drop(engine);
let store = wasmtime.Store.new(&engine);
@defer wasmtime.Store.drop(store);
let mut context = &store |> wasmtime.Store.context;
let mut linker = wasmtime.Linker.new(&engine);

@defer wasmtime.Linker.drop(linker);

const WasmMemoryContext = @context wasmtime.Memory;

let print = (data :: Int32, length :: Int32) -> () => (
    let bytes :: Slice.t[Byte] = wasmtime.Memory.data(
        &(@current WasmMemoryContext),
        &context,
    ) |> Slice.subslice(data, length);
    let s :: &str = @native ''
        (StringView) {
            .buf = \(bytes.array),
            .length = \(bytes.length),
        }'';
    println!("\(s)");
);

&mut linker |> wasmtime.Linker.define(
    &context,
    "",
    "print",
    wasmtime.Func.wrap(print, &mut context),
);

let add_wat = (path :: &str) => (
    let path = format!("\(std.path.dirname(__FILE__))/\(path)");
    let wasm = wasmtime.wat2wasm(
        &std.fs.read_file_bytes(&path |> as_str)
            |> ArrayList.as_slice
    );
    let @"module" = wasmtime.Module.new(&engine, &wasm |> ArrayList.as_slice);
    @defer wasmtime.Module.drop(@"module");
    let instance = &linker
        |> wasmtime.Linker.instantiate(&mut context, &@"module");
    &mut linker |> wasmtime.Linker.define_instance(&context, "", &instance);
);

add_wat("1.wat");
add_wat("2.wat");

let memory = &linker
    |> wasmtime.Linker.get(&context, "", "memory")
    |> Option.unwrap
    |> wasmtime.Extern.into_memory
    |> Option.unwrap;

with WasmMemoryContext = memory;

let run :: (&mut wasmtime.Context) -> () = &linker
    |> wasmtime.Linker.get(&context, "", "run")
    |> Option.unwrap
    |> wasmtime.Extern.into_func
    |> Option.unwrap
    |> wasmtime.Func.unwrap(&context);
run(&mut context);
