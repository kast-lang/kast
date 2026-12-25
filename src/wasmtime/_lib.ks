module:

const ByteVec = @opaque_type "wasm_byte_vec_t";

const Error = @opaque_type "wasmtime_error_t*";

impl Error as module = (
    module:

    const check = (error :: Error) => (
        if @native "\(error) != NULL" then (
            let mut message_bytes :: ByteVec = @native "#uninitialized";
            @native "wasmtime_error_message(\(error), \(&mut message_bytes))";
            @native "wasmtime_error_delete(\(error))";
            let message :: &str = @native ''
                (StringView) {
                    .buf = \(message_bytes).data,
                    .length = \(message_bytes).size,
                }'';
            @defer @native "wasm_byte_vec_delete(\(&message_bytes))";
            panic(message);
        );
    );
);

const wat2wasm = (wat :: Slice.t[Byte]) -> ArrayList.t[Byte] => (
    let mut wasm_bytes :: ByteVec = @native "#uninitialized";
    (@native ''
        wasmtime_wat2wasm(
            \(wat.array),
            \(wat.length),
            \(&mut wasm_bytes)
        )'') |> Error.check;
    @defer @native "wasm_byte_vec_delete(\(&wasm_bytes))";
    let mut wasm = ArrayList.with_capacity(@native "\(wasm_bytes).size");
    @native "memcpy(\(&mut wasm)->buf, \(wasm_bytes).data, \(wasm_bytes).size)";
    @native "\(&mut wasm)->length = \(wasm_bytes).size";
    wasm
);

const Trap = @opaque_type "wasm_trap_t*";

impl Trap as module = (
    module:

    const check = (trap :: Trap) => (
        if @native "\(trap) != NULL" then (
            let mut message_bytes :: ByteVec = @native "#uninitialized";
            @native "wasm_trap_message(\(trap), \(&mut message_bytes))";
            @native "wasm_trap_delete(\(trap))";
            let message :: &str = @native ''
                (StringView) {
                    .buf = \(message_bytes).data,
                    .length = \(message_bytes).size,
                }'';
            @defer @native "wasm_byte_vec_delete(\(&message_bytes))";
            panic(message);
        );
    );
);

const Config = @opaque_type "wasm_config_t*";

impl Config as module = (
    module:

    const new = () -> Config => (
        let result = @native "wasm_config_new()";
        if @native "\(result) == NULL" then (
            panic("wasmtime.Config.new failed");
        );
        result
    );
);

const Engine = @opaque_type "wasm_engine_t*";

impl Engine as module = (
    module:

    const new = (config :: Config) -> Engine => (
        @native "#include <wasm.h>";
        @native "#include <wasmtime.h>";
        let result = @native "wasm_engine_new_with_config(\(config))";
        if @native "\(result) == NULL" then (
            panic("wasmtime.Engine.new failed");
        );
        result
    );

    const drop = (self :: Engine) => (
        @native "wasm_engine_delete(\(self))";
    );
);

const Store = @opaque_type "wasmtime_store_t*";

impl Store as module = (
    module:

    const new = (engine :: &Engine) -> Store => (
        let result = @native "wasmtime_store_new(*\(engine), NULL, NULL)";
        if @native "\(result) == NULL" then (
            panic("wasmtime.Store.new failed");
        );
        result
    );

    const context = (self :: &Store) -> Context => (
        @native "wasmtime_store_context(*\(self))"
    );

    const drop = (self :: Store) => (
        @native "wasmtime_store_delete(\(self))";
    );
);

const Context = @opaque_type "wasmtime_context_t*";

impl Context as module = (
    module:
    ()
);

const FuncType = @opaque_type "wasm_functype_t*";

impl FuncType as module = (
    module:

    const new_0_0 = () -> FuncType => (
        @native "wasm_functype_new_0_0()"
    );

    const new_2_0 = (arg0 :: ValType, arg1 :: ValType) -> FuncType => (
        @native "wasm_functype_new_2_0(\(arg0), \(arg1))"
    );

    const delete = (self :: FuncType) => (
        @native "wasm_functype_delete(\(self))"
    );
);

const ValTypeKind = @opaque_type "wasm_valkind_t";
const ValType = @opaque_type "wasm_valtype_t*";

impl ValType as module = (
    module:

    const new = (kind :: ValTypeKind) -> ValType => (
        @native "wasm_valtype_new(\(kind))"
    );

    const delete = (self :: ValType) => (
        @native "wasm_valtype_delete(\(self))";
    );
);

const ValRaw = @opaque_type "wasmtime_val_raw_t";

const ValTypeTrait = [Self] newtype {
    .val_type :: () -> ValType,
    .from_raw_val :: ValRaw -> Self,
};

impl Int32 as ValTypeTrait = {
    .val_type = () => ValType.new(@native "WASM_I32"),
    .from_raw_val = raw => @native "\(raw).i32",
};

const Extern = @opaque_type "wasmtime_extern_t";

impl Extern as module = (
    module:

    const into_func = (self :: Extern) -> Option.t[Func] => (
        if @native "\(self).kind == WASMTIME_EXTERN_FUNC" then (
            :Some (@native "\(self).of.func")
        ) else (
            :None
        )
    );

    const into_memory = (self :: Extern) -> Option.t[Memory] => (
        if @native "\(self).kind == WASMTIME_EXTERN_MEMORY" then (
            :Some (@native "\(self).of.memory")
        ) else (
            :None
        )
    );
);

const IntoExtern = [Self] newtype {
    .into_extern :: Self -> Extern,
};

const Memory = @opaque_type "wasmtime_memory_t";

impl Memory as module = (
    module:

    const data = (
        self :: &Memory,
        context :: &Context,
    ) -> Slice.t[Byte] => {
        .array = @native "wasmtime_memory_data(*\(context), \(self))",
        .length = @native "wasmtime_memory_data_size(*\(context), \(self))"
    };
    const data_mut = (
        self :: &Memory,
        context :: &mut Context,
    ) -> Slice.mutable[Byte] => {
        .array = @native "wasmtime_memory_data(*\(context), \(self))",
        .length = @native "wasmtime_memory_data_size(*\(context), \(self))"
    };
);

const Func = @opaque_type "wasmtime_func_t";

impl Func as IntoExtern = {
    .into_extern = self => @native ''
        (wasmtime_extern_t) {
            .kind = WASMTIME_EXTERN_FUNC,
            .of.func = \(self),
        }'',
};

const FromFunc = [Self] newtype {
    .from_func :: (Func, &Context) -> Self,
};

const IntoFunc = [Self] newtype {
    .into_func :: (Self, &mut Context) -> Func,
};

impl Func as module = (
    module:

    const wrap = [F] (f :: F, context :: &mut Context) -> Func => (
        (F as IntoFunc).into_func(f, context)
    );

    const unwrap = [F] (self :: Func, context :: &Context) -> F => (
        (F as FromFunc).from_func(self, context)
    );
);

(
    const F = type ((&mut Context) -> ());
    impl F as FromFunc = {
        .from_func = (func, context) => (
            let expected_functype = FuncType.new_0_0();
            @defer FuncType.delete(expected_functype);
            let actual_functype = @native ''
                wasmtime_func_type(*\(context), \(&func))'';
            @defer FuncType.delete(actual_functype);
            -- todo drop func with closure
            @move (context :: &mut Context) -> () => (
                @native ''
                    wasmtime_context_set_data(
                        *\(context),
                        \(&mut (@context))
                    )'';
                let mut trap = @native "#uninitialized";
                (@native ''
                    wasmtime_func_call_unchecked(
                        *\(context),
                        \(&func),
                        NULL,
                        0,
                        \(&mut trap))'') |> Error.check;
                Trap.check(trap);
            )
        ),
    };
);
(
    const Arg0 = Int32;
    const Arg1 = Int32;
    const F = type ((Int32, Int32) -> ());
    impl F as IntoFunc = {
        .into_func = (self, context) => (
            let functype = FuncType.new_2_0(
                (Arg0 as ValTypeTrait).val_type(),
                (Arg1 as ValTypeTrait).val_type(),
            );
            @defer FuncType.delete(functype);
            let f = fn @call "C" (
                env :: std.target.c.void_ptr,
                caller :: @opaque_type "wasmtime_caller_t*",
                args_and_results :: @opaque_type "wasmtime_val_raw_t*",
                num_args_and_results :: @opaque_type "size_t",
            ) -> Trap => (
                let context :: Context = @native "wasmtime_caller_context(\(caller))";
                let &@context = @native "wasmtime_context_get_data(\(context))";
                let f :: &F = @native "\(env)";
                let result :: () = f^(
                    (Arg0 as ValTypeTrait).from_raw_val(
                        @native "\(args_and_results)[0]"
                    ),
                    (Arg1 as ValTypeTrait).from_raw_val(
                        @native "\(args_and_results)[1]"
                    ),
                );
                @native "NULL"
            );
            let finalizer = fn @call "C" (
                env :: std.target.c.void_ptr,
            ) => (
                let box :: Box.t[F] = @native ''
                    (\(type (Box.t[F]))_from_raw(\(env), \(F)))'';
            );
            let mut func = @native "#uninitialized";
            @native ''
                wasmtime_func_new_unchecked(
                    *\(context),
                    \(functype),
                    \(f),
                    \(Box.new(self) |> Box.leak),
                    \(finalizer),
                    \(&mut func))'';
            func
        ),
    };
);

const Linker = @opaque_type "wasmtime_linker_t*";

impl Linker as module = (
    module:

    const new = (engine :: &Engine) -> Linker => (
        let result = @native "wasmtime_linker_new(*\(engine))";
        if @native "\(result) == NULL" then (
            panic("wasmtime.Linker.new failed");
        );
        result
    );

    const drop = (self :: Linker) => (
        @native "wasmtime_linker_delete(\(self))";
    );

    const instantiate = (
        self :: &Linker,
        context :: &mut Context,
        @"module" :: &Module,
    ) -> Instance => (
        let mut instance = @native "#uninitialized";
        let mut trap :: Trap = @native "#uninitialized";
        (@native ''
            wasmtime_linker_instantiate(
                *\(self),
                *\(context),
                *\(@"module"),
                \(&mut instance),
                \(&mut trap)
            )'') |> Error.check;
        Trap.check(trap);
        instance
    );

    const define = [T] (
        self :: &mut Linker,
        context :: &Context,
        module_name :: &str,
        name :: &str,
        item :: T,
    ) => (
        let extern = (T as IntoExtern).into_extern(item);
        @native ''
            wasmtime_linker_define(
                *\(self),
                *\(context),
                \(module_name).buf,
                \(module_name).length,
                \(name).buf,
                \(name).length,
                \(&extern))'';
    );

    const define_instance = (
        self :: &mut Linker,
        context :: &Context,
        module_name :: &str,
        instance :: &Instance,
    ) => (
        (@native ''
            wasmtime_linker_define_instance(
                *\(self),
                *\(context),
                \(module_name).buf,
                \(module_name).length,
                \(instance)
            )'') |> Error.check;
    );

    const get = (
        self :: &Linker,
        context :: &Context,
        module_name :: &str,
        name :: &str,
    ) -> Option.t[Extern] => (
        let mut result = @native "#uninitialized";
        if (
            @native ''
                wasmtime_linker_get(
                    *\(self),
                    *\(context),
                    \(module_name).buf,
                    \(module_name).length,
                    \(name).buf,
                    \(name).length,
                    \(&mut result)
                )''
        ) then (
            :Some result
        ) else (
            :None
        )
    );
);

const Module = @opaque_type "wasmtime_module_t*";

impl Module as module = (
    module:

    const Self = Module;

    const new = (
        engine :: &Engine,
        data :: Slice.t[Byte],
    ) -> Self => (
        let mut result = @native "#uninitialized";
        (@native ''
            wasmtime_module_new(
                *\(engine),
                \(data.array),
                \(data.length),
                \(&mut result)
            )'') |> Error.check;
        result
    );

    const drop = (self :: Module) => (
        @native "wasmtime_module_delete(\(self))";
    );
);

const Instance = @opaque_type "wasmtime_instance_t";

impl Instance as module = (
    module:
    ()
);
